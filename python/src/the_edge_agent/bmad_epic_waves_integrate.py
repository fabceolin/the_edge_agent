"""Per-story integration for the BMAD epic-waves example workflow.

This is the merge QUEUE: instead of waiting for every story of a wave to finish
and then merging them in a loop, each story's DOT node ends with

    prepare-worktree && tea run bmad-story-cycle && merge

so a story integrates the moment its own review approves, and the next merge
starts exactly when the previous one finishes — the serialization comes from the
``flock`` in :mod:`the_edge_agent.bmad_epic_waves_lock`, which also holds against
sibling invocations of the workflow.

Everything here is deterministic git plumbing: no LLM decides whether something
merged.  A merge only counts when the story tip is provably reachable from the
target branch afterwards, and anything else is fail-closed — the branch and the
worktree survive for the sweeper (``merge_worktrees``) or for a human.

Both stages write a JSON receipt per story so the parent workflow can reconcile
what happened out-of-process without re-deriving it from log scraping.
"""

from __future__ import annotations

import argparse
import json
import os
import re
import subprocess
import sys
from datetime import date
from pathlib import Path
from typing import Iterable, Sequence

from the_edge_agent.bmad_epic_waves_git import (
    branch_has_unmerged_commits,
    branch_tip,
    is_ancestor,
)
from the_edge_agent.bmad_epic_waves_lock import (
    IntegrationLockTimeout,
    OrphanStashError,
    integration_lock,
)

EXIT_OK = 0
EXIT_REFUSED = 1
EXIT_LOCK_TIMEOUT = 3
EXIT_ORPHAN_STASH = 4

OK_STATUSES = frozenset({"merged", "already_merged", "merged_status_pending", "prepared", "resumed"})


def _git(repo: str | Path, *args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["git", *args], cwd=repo, capture_output=True, text=True, check=False
    )


def _out(repo: str | Path, *args: str) -> str:
    return _git(repo, *args).stdout.strip()


# --------------------------------------------------------------------------
# receipts
# --------------------------------------------------------------------------


def write_receipt(receipts_dir: str | Path | None, receipt: dict) -> None:
    """One file per (story, stage) — the merge receipt must not bury the prepare
    receipt, which is the only record of the base the branch was cut from."""
    if not receipts_dir:
        return
    directory = Path(receipts_dir)
    directory.mkdir(parents=True, exist_ok=True)
    safe = re.sub(r"[^A-Za-z0-9._-]+", "-", str(receipt.get("key", "unknown")))
    stage = re.sub(r"[^A-Za-z0-9._-]+", "-", str(receipt.get("stage", "stage")))
    (directory / f"{safe}.{stage}.json").write_text(json.dumps(receipt, indent=2, sort_keys=True))


def read_receipts(receipts_dir: str | Path | None) -> dict[str, dict[str, dict]]:
    """Load the in-flight receipts as ``{story_key: {stage: receipt}}``."""
    if not receipts_dir or not os.path.isdir(receipts_dir):
        return {}
    receipts: dict[str, dict[str, dict]] = {}
    for path in sorted(Path(receipts_dir).glob("*.json")):
        try:
            data = json.loads(path.read_text())
        except (OSError, ValueError):
            continue
        key, stage = data.get("key"), data.get("stage")
        if key and stage:
            receipts.setdefault(key, {})[stage] = data
    return receipts


def read_receipt(receipts_dir: str | Path | None, key: str, stage: str) -> dict:
    return (read_receipts(receipts_dir).get(key) or {}).get(stage) or {}


# --------------------------------------------------------------------------
# sprint-status
# --------------------------------------------------------------------------


def mark_stories_done(
    lines: Sequence[str],
    keys: Iterable[str],
    today: str,
    status: str = "done",
) -> tuple[list[str], list[str]]:
    """Flip ``key: <old status>`` to ``key: <status>`` for the given keys.

    Line-oriented on purpose (same as the sweeper it is shared with): rewriting
    the file through a YAML dumper would drop the comments and the key order
    that make ``sprint-status.yaml`` readable in review.

    ``status`` is ``done`` for the normal path and ``review`` for a story that
    merged under a manual review handoff (``review_handoff=manual``): the code
    landed, but no reviewer ever approved it, and writing ``done`` there would
    make the sprint board claim an approval nobody gave.
    """
    wanted = set(keys)
    marked: list[str] = []
    out: list[str] = []
    for line in lines:
        match = re.match(r"^(\s*)([A-Za-z0-9_-]+):\s*(.+)$", line)
        if match and match.group(2) in wanted:
            indent, key, rest = match.group(1), match.group(2), match.group(3)
            comment = " " + rest[rest.index("#"):] if "#" in rest else ""
            out.append(f"{indent}{key}: {status}{comment}\n")
            marked.append(key)
        elif re.match(r"^\s*last_updated:\s*.*$", line):
            out.append(f"last_updated: {today}\n")
        else:
            out.append(line)
    return out, marked


def _commit_status(repo: str, sprint_status_rel: str, key: str, status: str = "done") -> tuple[bool, str]:
    add = _git(repo, "add", sprint_status_rel)
    if add.returncode != 0:
        return False, add.stderr.strip()
    # `--only` so a concurrent session's staged file cannot ride along on this
    # commit: the lock protects this repo's integration steps, not somebody's
    # interactive `git add` in another terminal.
    commit = _git(
        repo,
        "commit",
        "--only",
        sprint_status_rel,
        "-m",
        f"chore(sprint): {key} -> {status} (bmad-epic-waves)",
    )
    if commit.returncode == 0:
        return True, ""
    blob = (commit.stdout + commit.stderr).lower()
    if "nothing to commit" in blob or "no changes added" in blob:
        return True, f"nothing to commit (already {status})"
    _git(repo, "restore", "--staged", "--worktree", sprint_status_rel)
    return False, (commit.stderr or commit.stdout).strip()


# --------------------------------------------------------------------------
# stages
# --------------------------------------------------------------------------


def _registered_worktrees(repo: str) -> dict[str, str]:
    """Return ``{real path: branch}`` of the worktrees; the branch is "" when detached."""
    found: dict[str, str] = {}
    current = ""
    for line in _git(repo, "worktree", "list", "--porcelain").stdout.splitlines():
        if line.startswith("worktree "):
            current = os.path.realpath(line.split(" ", 1)[1])
            found[current] = ""
        elif line.startswith("branch refs/heads/") and current:
            found[current] = line.removeprefix("branch refs/heads/")
    return found


def worktree_refusal(repo: str, path: str) -> str:
    """Return why ``path`` must not be deleted, or "" when nothing in it can be lost.

    A story that died before its first commit leaves its only copy of the work here,
    uncommitted. Ignored files do not count. The workflow itself writes no file in a
    story worktree, so every listed file belongs to an agent or to the user.
    """
    if not os.path.lexists(path):
        return ""
    by_hand = f"remove it by hand (git worktree remove --force {path})"
    if os.path.realpath(path) not in _registered_worktrees(repo):
        if os.path.isdir(path) and not os.listdir(path):
            return ""  # `git worktree add` accepts an empty directory
        return (
            f"{path} exists but is not a worktree of this repository; it was not deleted. "
            "Move it or delete it by hand, then run again"
        )
    top = _git(path, "rev-parse", "--show-toplevel")
    status = _git(path, "status", "--porcelain", "--untracked-files=normal")
    if status.returncode != 0 or os.path.realpath(top.stdout.strip()) != os.path.realpath(path):
        reason = (status.stderr or top.stderr).strip() or "its .git file is missing"
        return f"git status failed in the worktree {path}, so it was not deleted: {reason}. Repair it, or {by_hand}, then run again"
    if status.stdout.strip():
        return (
            f"the worktree {path} has uncommitted files, so it was not deleted. "
            f"Commit the files in that worktree, or {by_hand}, then run again:\n{status.stdout.rstrip()[:2000]}"
        )
    if not is_ancestor(repo, _out(path, "rev-parse", "HEAD")):
        return (
            f"the worktree {path} is on a commit that the target branch does not have, so it was not deleted. "
            f"Keep that commit in a branch, or {by_hand}, then run again"
        )
    return ""


def prepare_worktree(
    repo: str,
    key: str,
    branch: str,
    path: str,
    target: str,
    receipts_dir: str | None = None,
) -> dict:
    """Create this story's worktree from the CURRENT tip of the target branch.

    Deliberately lazy — one worktree per story, created when the story's node
    starts rather than all of them upfront.  With in-flight merges the stories
    this one depends on have already landed on ``target`` by now, so the dev
    agent sees their code instead of developing against a base that predates
    them.
    """
    receipt = {"key": key, "stage": "prepare", "branch": branch, "path": path, "target": target}

    contributes, tip = branch_has_unmerged_commits(repo, branch)
    if contributes:
        # A killed/restarted epic-waves run must resume the exact checkout that
        # owns the unintegrated branch. Never reset it here: its commits are the
        # recovery unit. A dirty tree is deliberately refused because uncommitted
        # files have no safe ownership or replay semantics.
        listed = _git(repo, "worktree", "list", "--porcelain").stdout.splitlines()
        registered_path = None
        current_path = None
        for line in listed:
            if line.startswith("worktree "):
                current_path = line.split(" ", 1)[1]
            elif line == f"branch refs/heads/{branch}" and current_path:
                registered_path = current_path
                break
        lost = bool(registered_path) and not os.path.exists(registered_path)
        if registered_path and not lost and os.path.realpath(registered_path) == os.path.realpath(path):
            dirty = _out(path, "status", "--porcelain")
            if dirty:
                receipt.update(
                    status="branch_not_integrated",
                    tip=tip,
                    notes=f"{branch}@{tip[:8]} is resumable but its worktree is dirty; refusing to discard uncommitted files",
                )
            else:
                receipt.update(status="resumed", tip=tip, reused=True, base=_out(repo, "rev-parse", target), notes="preserved story worktree reused")
            write_receipt(receipts_dir, receipt)
            return receipt
        if registered_path and not lost:
            receipt.update(status="branch_not_integrated", tip=tip, notes=f"{branch}@{tip[:8]} is checked out at another worktree: {registered_path}")
        else:
            os.makedirs(os.path.dirname(path) or ".", exist_ok=True)
            # --force: git still has the record of a directory that somebody deleted.
            add = _git(repo, "worktree", "add", *(["--force"] if lost else []), path, branch)
            if add.returncode == 0:
                receipt.update(status="resumed", tip=tip, reused=True, base=_out(repo, "rev-parse", target), notes="preserved branch reattached to worktree")
            else:
                receipt.update(status="branch_not_integrated", tip=tip, notes=f"{branch}@{tip[:8]} could not be reattached: {add.stderr.strip()}")
        write_receipt(receipts_dir, receipt)
        return receipt

    # The branch has no commit of its own, but the worktree can still hold the only
    # copy of the work of a story that died before its first commit.
    refusal = worktree_refusal(repo, path)
    if refusal:
        receipt.update(status="worktree_not_reusable", notes=refusal)
        write_receipt(receipts_dir, receipt)
        return receipt
    elsewhere = [
        p for p, b in _registered_worktrees(repo).items()
        if b == branch and p != os.path.realpath(path) and os.path.exists(p)
    ]
    if elsewhere:
        receipt.update(
            status="worktree_not_reusable",
            notes=f"{branch} is checked out at another worktree: {elsewhere[0]}. "
            "Check its uncommitted files, remove that worktree by hand, then run again",
        )
        write_receipt(receipts_dir, receipt)
        return receipt

    if os.path.exists(path):
        _git(repo, "worktree", "remove", "--force", path)
    _git(repo, "worktree", "prune")
    if tip:  # branch exists and is fully merged — safe to recycle the name
        _git(repo, "branch", "-D", branch)

    os.makedirs(os.path.dirname(path) or ".", exist_ok=True)
    add = _git(repo, "worktree", "add", "-b", branch, path, target)
    if add.returncode != 0:
        receipt.update(status="worktree_failed", notes=add.stderr.strip())
        write_receipt(receipts_dir, receipt)
        return receipt

    receipt.update(status="prepared", base=_out(repo, "rev-parse", target), notes="")
    write_receipt(receipts_dir, receipt)
    return receipt


def integrate_story(
    repo: str,
    key: str,
    branch: str,
    target: str,
    sprint_status_rel: str | None = None,
    mark_status: bool = True,
    worktree_path: str | None = None,
    receipts_dir: str | None = None,
    base: str | None = None,
    prior_merged_tip: str | None = None,
    story_status: str = "done",
) -> dict:
    """Merge one story branch into the target branch, with proof.

    Assumes the caller already holds the integration lock.

    ``base`` is the commit the worktree was cut from (recorded by the prepare
    stage).  It is what tells a branch that already merged apart from a branch
    where the dev committed nothing at all: both are ancestors of the target,
    but only the empty one still sits exactly on its base.  ``prior_merged_tip``
    answers the same question from the other side — an earlier receipt saying
    this exact tip already landed.  With neither, the empty reading wins: a
    story wrongly marked done costs more than a retry wrongly refused.

    ``story_status`` is what the sprint-status line becomes after a successful
    merge — ``review`` instead of ``done`` when the story-cycle handed the
    verdict back to a human (see ``story_sprint_status``).
    """
    receipt: dict = {"key": key, "stage": "merge", "branch": branch, "target": target}
    if base:
        receipt["base"] = base

    current = _out(repo, "rev-parse", "--abbrev-ref", "HEAD")
    if current != target:
        receipt.update(
            status="wrong_branch",
            notes=f"main repo is on '{current}', expected '{target}' — refusing to merge",
        )
        write_receipt(receipts_dir, receipt)
        return receipt

    tip = branch_tip(repo, branch)
    if not tip:
        receipt.update(status="missing_branch", notes=f"{branch} does not exist")
        write_receipt(receipts_dir, receipt)
        return receipt

    contributes, _ = branch_has_unmerged_commits(repo, branch)
    landed_before = bool(prior_merged_tip) and prior_merged_tip == tip
    if not contributes and not landed_before and (tip == base or base is None):
        # Nothing was ever committed on this branch: the dev produced no code, or
        # produced it somewhere else.  Merging would be a no-op that nonetheless
        # flips the story to done.
        receipt.update(
            status="empty_branch",
            tip=tip,
            notes=f"{branch} carries no commit beyond {(base or target)[:12]}",
        )
        write_receipt(receipts_dir, receipt)
        return receipt

    if is_ancestor(repo, tip):
        # Idempotent: a retry, or the sweeper running after an in-flight merge.
        receipt.update(status="already_merged", tip=tip, head=_out(repo, "rev-parse", "HEAD"))
        _cleanup_worktree(repo, worktree_path)
        write_receipt(receipts_dir, receipt)
        return receipt

    dirty = _out(repo, "status", "--porcelain")
    if dirty:
        receipt.update(
            status="dirty_target",
            tip=tip,
            notes="main repo has uncommitted changes; branch and worktree kept:\n" + dirty[:2000],
        )
        write_receipt(receipts_dir, receipt)
        return receipt

    pre_head = _out(repo, "rev-parse", "HEAD")
    merge = _git(repo, "merge", "--no-ff", branch, "-m", f"merge: story {key} (bmad-epic-waves)")

    if merge.returncode != 0:
        conflicts = [
            f for f in _out(repo, "diff", "--name-only", "--diff-filter=U").splitlines() if f.strip()
        ]
        _git(repo, "merge", "--abort")
        receipt.update(
            status="conflict",
            tip=tip,
            pre_head=pre_head,
            conflicts=conflicts,
            notes=(merge.stderr or merge.stdout).strip()[:2000],
        )
        write_receipt(receipts_dir, receipt)
        return receipt

    if not is_ancestor(repo, tip):
        # A merge that reports success without making the story tip reachable
        # integrated nothing; rolling back keeps the target branch honest.
        reset = _git(repo, "reset", "--hard", pre_head)
        receipt.update(
            status="no_ancestry",
            tip=tip,
            pre_head=pre_head,
            notes=f"merge left {tip[:8]} unreachable; rollback rc={reset.returncode}",
        )
        write_receipt(receipts_dir, receipt)
        return receipt

    receipt.update(status="merged", tip=tip, pre_head=pre_head, head=_out(repo, "rev-parse", "HEAD"))

    if mark_status and sprint_status_rel:
        ok, notes = _mark_one(repo, sprint_status_rel, key, story_status)
        if ok:
            receipt["sprint_status"] = story_status
            receipt["head"] = _out(repo, "rev-parse", "HEAD")
        else:
            # The code IS integrated; only the bookkeeping failed.  Downgrading
            # this to a failure would abort dependent stories over a status
            # line the sweeper can still fix at the end of the run.
            receipt.update(status="merged_status_pending", sprint_status="pending", notes=notes)

    _cleanup_worktree(repo, worktree_path)
    write_receipt(receipts_dir, receipt)
    return receipt


def _mark_one(repo: str, sprint_status_rel: str, key: str, status: str = "done") -> tuple[bool, str]:
    full = os.path.join(repo, sprint_status_rel)
    if not os.path.isfile(full):
        return False, f"{sprint_status_rel} not found"
    with open(full) as handle:
        lines = handle.readlines()
    new_lines, marked = mark_stories_done(lines, [key], date.today().isoformat(), status)
    if not marked:
        # Nothing written on purpose: bumping last_updated for a key that is not
        # even in the file would leave a diff with no story behind it.
        return False, f"{key} not found in {sprint_status_rel}"
    with open(full, "w") as handle:
        handle.writelines(new_lines)
    try:
        import yaml

        yaml.safe_load(open(full))
    except Exception as exc:  # noqa: BLE001 - any parse failure must roll back
        _git(repo, "restore", "--staged", "--worktree", sprint_status_rel)
        return False, f"sprint-status became invalid YAML ({exc}); reverted"
    return _commit_status(repo, sprint_status_rel, key, status)


def story_sprint_status(receipts_dir: str | None, key: str) -> str:
    """``review`` when the story-cycle finished under a manual review handoff.

    The story-cycle writes a ``story`` receipt carrying its own ``final_status``.
    ``manual_review`` means committed and integrable, but never approved — the
    human still owes it a review, so the sprint board must say ``review``.
    Anything else (including no receipt at all, which is the pre-handoff shape)
    keeps the historical ``done``.
    """
    return "review" if read_receipt(receipts_dir, key, "story").get("final_status") == "manual_review" else "done"


def _cleanup_worktree(repo: str, worktree_path: str | None) -> None:
    if worktree_path and os.path.exists(worktree_path):
        _git(repo, "worktree", "remove", "--force", worktree_path)


# --------------------------------------------------------------------------
# CLI
# --------------------------------------------------------------------------


def _add_common(parser: argparse.ArgumentParser) -> None:
    parser.add_argument("--repo", required=True, help="main repository (never a worktree)")
    parser.add_argument("--key", required=True, help="story key")
    parser.add_argument("--branch", required=True, help="story branch")
    parser.add_argument("--target", required=True, help="integration branch")
    parser.add_argument("--receipts", default=None, help="directory for the JSON receipts")
    parser.add_argument("--lock-timeout", type=float, default=None)
    parser.add_argument(
        "--allow-orphan-stash",
        action="store_true",
        help="skip the orphan-stash guard (fail-closed by default)",
    )


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(prog="bmad-epic-waves-integrate")
    sub = parser.add_subparsers(dest="stage", required=True)

    prepare = sub.add_parser("prepare", help="create this story's worktree from the current target tip")
    _add_common(prepare)
    prepare.add_argument("--path", required=True, help="worktree path")

    merge = sub.add_parser("merge", help="merge this story into the target branch")
    _add_common(merge)
    merge.add_argument("--path", default=None, help="worktree path to remove after a successful merge")
    merge.add_argument("--sprint-status", default=None, help="sprint-status.yaml, relative to the repo")
    merge.add_argument("--base", default=None, help="commit the branch was cut from (default: the prepare receipt)")
    merge.add_argument("--no-mark-status", action="store_true", help="merge only, leave status to the sweeper")
    merge.add_argument(
        "--status",
        default=None,
        help="sprint-status value to write (default: 'review' when the story receipt says manual_review, else 'done')",
    )

    return parser


def main(argv: Sequence[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    repo = os.path.realpath(args.repo)
    timeout = args.lock_timeout if args.lock_timeout is not None else None

    lock_kwargs = {"owner": f"{args.stage}:{args.key}", "check_stash": not args.allow_orphan_stash}
    if timeout is not None:
        lock_kwargs["timeout"] = timeout

    try:
        with integration_lock(repo, **lock_kwargs):
            if args.stage == "prepare":
                receipt = prepare_worktree(
                    repo, args.key, args.branch, args.path, args.target, args.receipts
                )
            else:
                base = args.base or read_receipt(args.receipts, args.key, "prepare").get("base")
                prior = read_receipt(args.receipts, args.key, "merge")
                prior_tip = prior.get("tip") if prior.get("status") in (
                    "merged", "already_merged", "merged_status_pending"
                ) else None
                receipt = integrate_story(
                    repo,
                    args.key,
                    args.branch,
                    args.target,
                    story_status=args.status or story_sprint_status(args.receipts, args.key),
                    sprint_status_rel=args.sprint_status,
                    mark_status=not args.no_mark_status,
                    worktree_path=args.path,
                    receipts_dir=args.receipts,
                    base=base,
                    prior_merged_tip=prior_tip,
                )
    except IntegrationLockTimeout as exc:
        print(f"{args.key}: {exc}", file=sys.stderr)
        write_receipt(args.receipts, {"key": args.key, "stage": args.stage, "status": "lock_timeout", "notes": str(exc)})
        return EXIT_LOCK_TIMEOUT
    except OrphanStashError as exc:
        print(f"{args.key}: {exc}", file=sys.stderr)
        write_receipt(args.receipts, {"key": args.key, "stage": args.stage, "status": "orphan_stash", "notes": str(exc)})
        return EXIT_ORPHAN_STASH

    status = receipt.get("status", "unknown")
    notes = receipt.get("notes") or ""
    stream = sys.stdout if status in OK_STATUSES else sys.stderr
    print(f"{args.key}: {args.stage} -> {status}" + (f" ({notes})" if notes else ""), file=stream)
    return EXIT_OK if status in OK_STATUSES else EXIT_REFUSED


if __name__ == "__main__":  # pragma: no cover - CLI entry point
    raise SystemExit(main())
