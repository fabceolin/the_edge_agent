"""Deferred end-of-epic parallel batch code review for BMAD epic-waves.

When ``bmad-epic-waves`` runs with ``review_mode: "batch_end"``, every story in
the dependency waves executes without per-story code review
(``max_review_cycles=0``, ``review_handoff="manual"``) and merges onto the
target branch with ``sprint-status.yaml`` set to ``review``.

After all waves integrate, this module orchestrates the deferred review stage:

1. Groups integrated stories pending review by epic into balanced batches.
2. Runs parallel, strictly read-only cross-model adversarial reviews across one
   or more CLI providers (``agy``, ``claude``, ``codex``) with automatic
   cross-provider fallback and resumable per-round caching. With
   ``integration_pass``, one more reviewer reads the whole run and looks only
   for defects between stories; its verdicts can reopen or block a story, never
   approve one that its batch did not approve.
3. Parses the structured ``## Veredito por Story`` table and verified findings
   fail-closed (missing stories, unparseable output, or contradictory
   CRITICAL/HIGH counts are never treated as ``APPROVED``).
4. Optionally runs a consolidated fix -> full-suite test -> commit -> focused
   cross-model re-verification loop (including previously approved stories
   whose files overlap the fix diff) up to ``max_rounds``.
5. Promotes only verified ``APPROVED`` stories from ``review`` to ``done`` in
   ``sprint-status.yaml`` (preserving comments and validating YAML) and writes
   a consolidated Markdown report plus JSON summary.

Can also be invoked directly as a standalone CLI:

    python -m the_edge_agent.bmad_epic_waves_batch_review --repo ... --stories ...

Each run writes ``batch-review-run.json`` in its output directory. The CLI reads
it, so a later review of the pending stories keeps the base of the run, its full
story list and any open integration verdict. The report prints that command.
"""

from __future__ import annotations

import argparse
import concurrent.futures
import hashlib
import json
import math
import os
import re
import shlex
import subprocess
import sys
import tempfile
import time
from dataclasses import asdict, dataclass, field, replace
from datetime import date
from itertools import combinations
from pathlib import Path
from typing import Any, Callable, Iterable, Mapping, Sequence

import yaml

from the_edge_agent.bmad_epic_waves_git import (
    _safe_ref_component,
    branch_tip,
    heartbeat_main_repo_lock,
    is_ancestor,
)
from the_edge_agent.bmad_epic_waves_integrate import mark_stories_done
from the_edge_agent.bmad_harness import (
    DEFAULT_DEV_MODELS as DEFAULT_FIX_MODELS,
    DEFAULT_REVIEW_MODELS,
    SUPPORTED_HARNESS_FAMILIES,
    resolve_harness,
)

VALID_HARNESSES = SUPPORTED_HARNESS_FAMILIES

DEFAULT_REVIEW_EFFORT: dict[str, str] = {
    "agy": "",
    "claude": "high",
    "codex": "high",
}

DEFAULT_FIX_EFFORT: dict[str, str] = {
    "agy": "",
    "claude": "high",
    "codex": "xhigh",
}


INTEGRATION_BATCH_ID = "INTEGRATION"

RUN_METADATA_NAME = "batch-review-run.json"
# Ends every halt on a record: no option skips one.
DELETE_RECORD_ACTION = (
    f"If a run named here is obsolete, delete its {RUN_METADATA_NAME} file and repeat the review. "
    "Its open findings are lost, and its stories can then be promoted without the integration pass."
)

# Replaces a secret in the printed rerun command. The CLI refuses it.
REDACTED = "[REDACTED]"

# Most severe first. A story takes the most severe of its two verdicts.
_VERDICT_SEVERITY = ("BLOCKED", "CHANGES_REQUESTED", "ERROR", "MISSING", "APPROVED")


# ---------------------------------------------------------------------------
# Data structures
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class ProviderSpec:
    harness: str
    model: str
    workers: int = 4
    effort: str = ""
    timeout: int = 1800
    command: str = ""
    sandbox: str = ""

    def __post_init__(self) -> None:
        spec = resolve_harness(self.harness, command=self.command, field_name="harness")
        object.__setattr__(self, "harness", spec.family)
        object.__setattr__(self, "command", spec.command)

    @property
    def executable(self) -> str:
        return self.command or self.harness

    def identity(self) -> tuple[str, str, str]:
        return (self.harness, self.executable, self.model)

    def label(self) -> str:
        return f"{self.executable}:{self.model}"


@dataclass(frozen=True)
class StoryReviewInput:
    key: str
    short_id: str
    epic_num: str
    story_file: str
    merge_sha: str = ""
    files_changed: tuple[str, ...] = ()


@dataclass(frozen=True)
class ReviewBatch:
    batch_id: str
    title: str
    epic_num: str
    stories: tuple[StoryReviewInput, ...]
    primary_provider_idx: int = 0


@dataclass(frozen=True)
class ReviewFinding:
    severity: str  # CRITICAL | HIGH | MEDIUM
    story_key: str
    story_short_id: str
    title: str
    location: str
    body: str
    batch_id: str
    round_num: int
    # Integration pass only: every story of the run that the finding names.
    involved_keys: tuple[str, ...] = ()


@dataclass(frozen=True)
class StoryVerdict:
    key: str
    short_id: str
    verdict: str  # APPROVED | CHANGES_REQUESTED | BLOCKED | MISSING | ERROR
    critical: int
    high: int
    medium: int
    summary: str
    batch_id: str
    provider: str
    model: str
    round_num: int


@dataclass(frozen=True)
class ParsedBatchReport:
    table_found: bool
    verdicts: dict[str, StoryVerdict]
    findings: tuple[ReviewFinding, ...]
    missing_keys: tuple[str, ...]
    warnings: tuple[str, ...] = ()
    # Lines of the findings section that look like a finding and could not be read.
    unread_findings: tuple[str, ...] = ()

    @property
    def is_valid(self) -> bool:
        return self.table_found and not self.missing_keys and not self.unread_findings

    @property
    def is_clean(self) -> bool:
        """Every story is approved. A finding that blocks a story already changed its verdict."""
        return self.is_valid and all(v.verdict == "APPROVED" for v in self.verdicts.values())


@dataclass
class BatchReviewConfig:
    repo_path: str
    story_keys: list[str]
    sprint_status_path: str = "_bmad-output/implementation-artifacts/sprint-status.yaml"
    implementation_artifacts_dir: str = "_bmad-output/implementation-artifacts"
    target_branch: str = "main"
    run_base_head: str = ""
    merged_tips: dict[str, str] = field(default_factory=dict)
    output_dir: str = ""
    providers: list[ProviderSpec] = field(default_factory=list)
    fallback_providers: list[ProviderSpec] = field(default_factory=list)
    fix_harness: str = "agy"
    fix_command: str = ""
    fix_model: str = ""
    fix_timeout: int = 3600
    max_stories_per_batch: int = 4
    max_parallel: int = 4
    max_rounds: int = 2
    auto_fix: bool = True
    defer_tests: bool = False
    test_command: str = ""
    test_timeout: int = 1800
    communication_language: str = "Português"
    extra_rules: str = ""
    promote_approved: bool = True
    lock_owner: str = ""
    # One more read-only review over ``run_base_head..HEAD``, for defects between
    # stories. It runs when round 1 has more than one batch, or when forced.
    integration_pass: bool = False
    integration_force: bool = False
    integration_story_keys: list[str] = field(default_factory=list)  # added to story_keys


# ---------------------------------------------------------------------------
# Provider normalization & validation
# ---------------------------------------------------------------------------


def normalize_provider_spec(
    raw: str | dict | ProviderSpec,
    *,
    default_workers: int = 4,
    default_timeout: int = 1800,
) -> ProviderSpec:
    """Normalize a string (``'claude'``, ``'claude-b'``, ``'claude:/path/bin'``) or dict into a validated ``ProviderSpec``."""
    if isinstance(raw, ProviderSpec):
        return raw
    if isinstance(raw, str):
        spec = resolve_harness(raw, field_name="batch review harness")
        return ProviderSpec(
            harness=spec.family,
            command=spec.command,
            model=DEFAULT_REVIEW_MODELS[spec.family],
            workers=max(1, int(default_workers)),
            effort=DEFAULT_REVIEW_EFFORT[spec.family],
            timeout=max(60, int(default_timeout)),
        )
    if isinstance(raw, dict):
        raw_h = str(raw.get("harness") or "").strip()
        raw_cmd = str(raw.get("command") or "").strip()
        if not raw_h and not raw_cmd:
            raise ValueError(
                f"batch review harness inválido: {raw_h!r}; use 'agy', 'claude', 'codex', "
                "um wrapper com esse prefixo (ex.: 'claude-b') ou '<família>:<binário>'"
            )
        spec = resolve_harness(raw_h, command=raw_cmd, field_name="batch review harness")
        model = str(raw.get("model") or DEFAULT_REVIEW_MODELS[spec.family]).strip()
        workers = max(1, int(raw.get("workers", default_workers)))
        effort = str(raw.get("effort", DEFAULT_REVIEW_EFFORT[spec.family]) or "").strip()
        timeout = max(60, int(raw.get("timeout", default_timeout)))
        sandbox = str(raw.get("sandbox") or "").strip()
        return ProviderSpec(
            harness=spec.family,
            command=spec.command,
            model=model,
            workers=workers,
            effort=effort,
            timeout=timeout,
            sandbox=sandbox,
        )
    raise ValueError(f"Provider inválido para batch_review: {raw!r}")


def resolve_review_providers(
    *,
    review_harness: str = "agy",
    review_model: str = "",
    review_harness_command: str = "",
    batch_review_providers: Sequence[str | dict | ProviderSpec] | None = None,
    review_fallback_harness: str = "",
    review_fallback_model: str = "",
    review_fallback_command: str = "",
    max_parallel: int = 4,
    timeout: int = 1800,
) -> tuple[list[ProviderSpec], list[ProviderSpec]]:
    """Resolve primary pool providers and fallback providers.

    - ``batch_review_providers`` configures load-balanced parallel pools that
      also cross-fallback to one another on failure.
    - ``review_fallback_harness`` adds a fallback-only provider (never used
      unless the primary provider fails).
    """
    pools: list[ProviderSpec] = []
    if batch_review_providers:
        for item in batch_review_providers:
            pools.append(
                normalize_provider_spec(
                    item, default_workers=max_parallel, default_timeout=timeout
                )
            )
    else:
        primary_spec = resolve_harness(
            review_harness,
            command=review_harness_command,
            default_family="agy",
            field_name="review_harness",
        )
        primary_m = str(review_model or DEFAULT_REVIEW_MODELS[primary_spec.family]).strip()
        pools.append(
            ProviderSpec(
                harness=primary_spec.family,
                command=primary_spec.command,
                model=primary_m,
                workers=max(1, int(max_parallel)),
                effort=DEFAULT_REVIEW_EFFORT[primary_spec.family],
                timeout=max(60, int(timeout)),
            )
        )

    fallbacks: list[ProviderSpec] = []
    fb_raw = str(review_fallback_harness or "").strip()
    fb_cmd = str(review_fallback_command or "").strip()
    if fb_raw or fb_cmd:
        fb_hspec = resolve_harness(
            fb_raw,
            command=fb_cmd,
            default_family="agy",
            field_name="review_fallback_harness",
        )
        fb_m = str(review_fallback_model or DEFAULT_REVIEW_MODELS[fb_hspec.family]).strip()
        fb_spec = ProviderSpec(
            harness=fb_hspec.family,
            command=fb_hspec.command,
            model=fb_m,
            workers=max(1, int(max_parallel)),
            effort=DEFAULT_REVIEW_EFFORT[fb_hspec.family],
            timeout=max(60, int(timeout)),
        )
        if not any(p.identity() == fb_spec.identity() for p in pools):
            fallbacks.append(fb_spec)

    return pools, fallbacks


# ---------------------------------------------------------------------------
# Git helpers & working-tree integrity guard
# ---------------------------------------------------------------------------


def _git(repo: str | Path, *args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["git", *args], cwd=str(repo), capture_output=True, text=True, check=False
    )


def _git_out(repo: str | Path, *args: str) -> str:
    return _git(repo, *args).stdout.strip()


@dataclass(frozen=True)
class TreeSnapshot:
    head: str
    status_lines: frozenset[str]
    diff_sha256: str


def snapshot_git_tree(
    repo: str | Path,
    *,
    ignore_prefixes: Sequence[str] = (),
) -> TreeSnapshot:
    """Capture HEAD, porcelain status lines, and working diff digest.

    Comparing two snapshots detects any mutation made by a read-only reviewer
    even in repositories that already carry unrelated dirty/untracked files
    from concurrent operator sessions.
    """
    head = _git_out(repo, "rev-parse", "HEAD")
    porcelain = _git(repo, "status", "--porcelain").stdout
    norm_ignores = tuple(p.strip("/") for p in ignore_prefixes if p and p.strip("/"))
    kept_lines: list[str] = []
    for raw in porcelain.splitlines():
        line = raw.rstrip("\n")
        if not line.strip():
            continue
        path_part = line[3:].strip().strip('"')
        if " -> " in path_part:
            path_part = path_part.split(" -> ", 1)[1].strip().strip('"')
        norm_path = path_part.strip("/")
        if norm_ignores and any(
            norm_path == pref or norm_path.startswith(pref + "/") for pref in norm_ignores
        ):
            continue
        kept_lines.append(line)
    status_lines = frozenset(kept_lines)
    diff_bytes = subprocess.run(
        ["git", "diff", "HEAD"], cwd=str(repo), capture_output=True, check=False
    ).stdout
    diff_hash = hashlib.sha256(diff_bytes).hexdigest()
    return TreeSnapshot(head=head, status_lines=status_lines, diff_sha256=diff_hash)


def _dirty_paths(snapshot: TreeSnapshot) -> list[str]:
    return sorted(line[3:].strip().strip('"') for line in snapshot.status_lines)


def _edited_paths(snapshot: TreeSnapshot) -> list[str]:
    """Return the tracked files with uncommitted edits. Untracked files do not count."""
    return sorted(
        line[3:].strip().strip('"') for line in snapshot.status_lines if not line.startswith("??")
    )


def _review_cache_key(snapshot: TreeSnapshot) -> str:
    """Name what the reviewers read: HEAD, and a digest of the uncommitted files if any."""
    head = snapshot.head[:12]
    if not snapshot.status_lines:
        return head
    dirty = "\n".join([snapshot.diff_sha256, *sorted(snapshot.status_lines)])
    return f"{head}+{hashlib.sha256(dirty.encode('utf-8', 'surrogateescape')).hexdigest()[:12]}"


def tree_mutated(before: TreeSnapshot, after: TreeSnapshot) -> tuple[bool, str]:
    """Return ``(mutated, reason)`` comparing two snapshots."""
    reasons: list[str] = []
    if before.head != after.head:
        reasons.append(f"HEAD changed ({before.head[:8]} -> {after.head[:8]})")
    added = sorted(after.status_lines - before.status_lines)
    removed = sorted(before.status_lines - after.status_lines)
    if added:
        reasons.append(f"new status entries: {added[:10]}")
    if removed:
        reasons.append(f"removed status entries: {removed[:10]}")
    if before.diff_sha256 != after.diff_sha256:
        reasons.append("working tree diff digest changed")
    return bool(reasons), "; ".join(reasons)


# ---------------------------------------------------------------------------
# Story discovery & balanced batch planning
# ---------------------------------------------------------------------------


def _natural_key(text: str) -> tuple[tuple[int, int | str], ...]:
    parts = re.split(r"(\d+)", str(text))
    return tuple((0, int(p)) if p.isdigit() else (1, p.lower()) for p in parts if p)


def _epic_prefix(key: str) -> str:
    return key.split("-", 1)[0] if "-" in key else "misc"


def compute_short_ids(keys: Sequence[str]) -> dict[str, str]:
    """Derive concise story IDs (e.g. ``111-2`` from ``111-2-tabela``) without collisions."""
    provisional: dict[str, str] = {}
    counts: dict[str, int] = {}
    for k in keys:
        short = "-".join(k.split("-")[:2]) if "-" in k else k
        provisional[k] = short
        counts[short] = counts.get(short, 0) + 1
    return {k: (k if counts[short] > 1 else short) for k, short in provisional.items()}


def discover_story_review_inputs(
    repo: str | Path,
    story_keys: Sequence[str],
    implementation_artifacts_dir: str = "_bmad-output/implementation-artifacts",
    run_base_head: str = "",
    merged_tips: dict[str, str] | None = None,
) -> list[StoryReviewInput]:
    """Collect merge commits, story file paths, and changed files for each story."""
    repo_path = Path(repo)
    tips = merged_tips or {}
    short_ids = compute_short_ids(story_keys)

    # Map story key -> merge commit SHA on target branch.
    merge_by_key: dict[str, str] = {}
    log_range = f"{run_base_head}..HEAD" if run_base_head else "HEAD"
    merges_out = _git(repo_path, "log", "--merges", "--format=%H %s", log_range).stdout
    for line in merges_out.splitlines():
        sha, _, subj = line.partition(" ")
        if subj.startswith("merge: story "):
            k = subj[len("merge: story ") :].split(" ", 1)[0].strip()
            if k and k not in merge_by_key:
                merge_by_key[k] = sha

    impl_rel = implementation_artifacts_dir.strip("/")
    results: list[StoryReviewInput] = []
    for key in sorted(story_keys, key=_natural_key):
        short_id = short_ids[key]
        epic_num = _epic_prefix(key)
        story_rel = f"{impl_rel}/{key}.md" if impl_rel else f"{key}.md"
        if not (repo_path / story_rel).is_file():
            matches = sorted((repo_path / impl_rel).glob(f"{short_id}-*.md")) if (repo_path / impl_rel).is_dir() else []
            if matches:
                story_rel = str(matches[0].relative_to(repo_path))

        merge_sha = merge_by_key.get(key, "")
        tip_sha = tips.get(key, "")
        changed: list[str] = []
        if merge_sha:
            diff_out = _git(repo_path, "diff", "--name-only", f"{merge_sha}^1", merge_sha).stdout
            changed = [f for f in diff_out.splitlines() if f.strip() and not f.startswith("_bmad-output/")]
        elif tip_sha:
            # Non-merge fallback: diff against parent of tip or show files touched by tip.
            diff_out = _git(repo_path, "show", "--pretty=", "--name-only", tip_sha).stdout
            changed = [f for f in diff_out.splitlines() if f.strip() and not f.startswith("_bmad-output/")]
            merge_sha = tip_sha

        results.append(
            StoryReviewInput(
                key=key,
                short_id=short_id,
                epic_num=epic_num,
                story_file=story_rel,
                merge_sha=merge_sha[:12] if merge_sha else "",
                files_changed=tuple(dict.fromkeys(changed)),
            )
        )
    return results


def plan_review_batches(
    stories: Sequence[StoryReviewInput],
    *,
    max_stories: int = 4,
    num_providers: int = 1,
) -> list[ReviewBatch]:
    """Group stories by epic into balanced batches of at most ``max_stories``."""
    if not stories:
        return []
    cap = max(1, int(max_stories))
    n_prov = max(1, int(num_providers))

    by_epic: dict[str, list[StoryReviewInput]] = {}
    for item in sorted(stories, key=lambda s: (_natural_key(s.epic_num), _natural_key(s.key))):
        by_epic.setdefault(item.epic_num, []).append(item)

    batches: list[ReviewBatch] = []
    seq = 0
    for epic_num in sorted(by_epic.keys(), key=_natural_key):
        group = by_epic[epic_num]
        n = len(group)
        chunks = math.ceil(n / cap)
        base, rem = divmod(n, chunks)
        offset = 0
        for part_idx in range(chunks):
            size = base + (1 if part_idx < rem else 0)
            slice_items = tuple(group[offset : offset + size])
            offset += size
            seq += 1
            suffix = chr(ord("a") + part_idx) if chunks > 1 else ""
            batch_id = f"B{seq:02d}-epic-{epic_num}{suffix}"
            part_label = f" (parte {chr(ord('A') + part_idx)})" if chunks > 1 else ""
            title = f"Epic {epic_num}{part_label}: " + ", ".join(s.short_id for s in slice_items)
            batches.append(
                ReviewBatch(
                    batch_id=batch_id,
                    title=title,
                    epic_num=epic_num,
                    stories=slice_items,
                    primary_provider_idx=(seq - 1) % n_prov,
                )
            )
    return batches


# ---------------------------------------------------------------------------
# Prompts (Round 1 full review, Round 2+ fix verification, and Fix agent)
# ---------------------------------------------------------------------------


_READ_ONLY_RULES = """\
- **100% READ-ONLY.** NEVER create, edit, delete, stage, or commit any file in the repository.
- NEVER run `git push`, `git add`, `git commit`, `git reset`, `git checkout`, `git stash`, or any destructive or production/deploy command.
- You may inspect files with read/grep tools and run read-only `git diff` / `git show` / `git log` commands.
- **Credential hygiene:** NEVER echo real credentials, API keys, tokens, or sensitive production PII in your output.
- **Background-process hygiene:** Before outputting your final response, make sure no background task or child process remains running (if your harness provides task management such as `manage_task`, list and kill all active tasks so the headless CLI exits cleanly).
"""


def _format_prior_findings(findings: Sequence[ReviewFinding]) -> str:
    return "\n".join(
        f"- **[{f.severity}] [{f.story_short_id}] {f.title}** (`{f.location}`)\n"
        + ("\n".join(f"  {line}" for line in f.body.splitlines()[:6]) if f.body else "")
        for f in findings
    )


def build_batch_review_prompt(
    batch: ReviewBatch,
    *,
    repo_path: str,
    head_sha: str,
    communication_language: str = "Português",
    round_num: int = 1,
    prior_findings: Sequence[ReviewFinding] = (),
    fix_commit_range: str = "",
    suite_status_note: str = "",
    extra_rules: str = "",
) -> str:
    """Build a strict read-only adversarial review prompt for one batch."""
    story_blocks: list[str] = []
    for s in batch.stories:
        if s.files_changed:
            files_preview = "\n".join(f"  - `{f}`" for f in s.files_changed[:40])
            if len(s.files_changed) > 40:
                extra = len(s.files_changed) - 40
                diff_hint = (
                    f"git diff --name-only {s.merge_sha}^1 {s.merge_sha}"
                    if s.merge_sha
                    else "git log --stat"
                )
                files_preview += f"\n  - ... (+{extra} more; run `{diff_hint}`)"
        else:
            files_preview = "  - (inspecione o arquivo da story e o histórico git no HEAD)"
        merge_line = (
            f"- Commit/Merge on target branch: `{s.merge_sha}` "
            f"(inspect diff with `git show {s.merge_sha}` or `git diff {s.merge_sha}^1 {s.merge_sha} -- <path>`)\n"
            if s.merge_sha
            else ""
        )
        story_blocks.append(
            f"### Story `{s.short_id}` (`{s.key}`)\n"
            f"- Story spec file: `{s.story_file}`\n"
            f"{merge_line}"
            f"- Non-bmad files changed ({len(s.files_changed)}):\n{files_preview}"
        )
    stories_text = "\n\n".join(story_blocks)

    round_section = ""
    if round_num > 1:
        findings_block = _format_prior_findings(prior_findings) or "- (verify fix overlap / no regression introduced)"
        range_note = (
            f"Inspect the fix diff with `git diff {fix_commit_range}` and verify the current files on disk at HEAD `{head_sha}`."
            if fix_commit_range
            else f"Inspect the current files on disk at HEAD `{head_sha}`."
        )
        round_section = f"""
## VERIFICATION ROUND #{round_num} FOCUS
This is a follow-up verification round after consolidated fixes were committed.
{range_note}

Prior findings / focus items to verify:
{findings_block}

Check BOTH:
1. Every prior finding above is genuinely fixed in the current HEAD `{head_sha}` (with regression tests where applicable).
2. The fix commit did NOT introduce any new CRITICAL, HIGH, or blocking MEDIUM defect or regression in these stories.
"""

    prior_rule = prior_section = ""
    if round_num > 1 and prior_findings:
        prior_rule = (
            " Um achado anterior que continua no HEAD é um achado aberto: relate-o de novo aqui."
            " Um achado corrigido vai só na seção `## Verificação dos Achados Anteriores`."
        )
        prior_section = """
## Verificação dos Achados Anteriores

(Uma linha para cada achado anterior corrigido. Não ponha aqui um achado ainda aberto.)
- [<story_id>] Título curto: CORRIGIDO, <prova com `caminho/arquivo:linha`>
"""

    suite_section = f"\n## CURRENT SUITE STATUS\n{suite_status_note}\n" if suite_status_note else ""
    extra_section = f"\n## REPOSITORY-SPECIFIC SAFETY RULES\n{extra_rules.strip()}\n" if extra_rules.strip() else ""
    expected_ids = ", ".join(f"`{s.short_id}`" for s in batch.stories)

    return f"""You are a senior adversarial code reviewer running a cross-model BMAD batch code review on repository `{repo_path}` at HEAD `{head_sha}`.
Batch: `{batch.batch_id}` — {batch.title} (Round #{round_num})

## STRICT SAFETY & READ-ONLY RULES
{_READ_ONLY_RULES}{extra_section}
## WHAT TO REVIEW
Review EVERY story in this batch ({expected_ids}) against the ACTUAL code currently at HEAD `{head_sha}` (not just the original merge commit, because later stories or post-integration fixes may have modified or resolved things — verify every potential finding directly on disk!).

{stories_text}
{round_section}{suite_section}
## ADVERSARIAL REVIEW LENSES (check all 6; report ONLY verified real defects)
1. **Acceptance Criteria & Invariants:** Any missing, broken, or partially satisfied AC from the story file?
2. **Security, PII & Secrets:** Secret/PII leak in logs, errors, HTML, exports, metrics, or admin; XSS; SSRF; SQL injection; tenant isolation/authorization bypass; privilege escalation.
3. **Fail-Closed, Concurrency & Idempotency:** Silent fallback hiding errors, missing transaction/lock/unique constraint, duplicate side-effect hazard, crash-recovery bug, timezone/clock bug, broken migration.
4. **Cross-Story Integration:** Any mismatch between stories in this batch or with the rest of HEAD `{head_sha}` (wrong imports, divergent schemas, overridden triggers/routes, broken CLI/API contracts).
5. **Infra, Config, SQL & Runbooks:** Misconfigured env/secrets/guards, test-vs-prod leak, or runbook step contradicting code.
6. **Verification Gaps:** Tests that pass superficially (over-mocked, wrong assertion) while leaving a real production defect uncovered.

## NOISE FILTER (CRITICAL)
- Do NOT report style nits, cosmetic preferences, doc wording, or speculative "what-if" issues.
- Report ONLY **CRITICAL**, **HIGH**, and genuinely impactful **MEDIUM** defects that you **verified directly in the current HEAD `{head_sha}` files** with exact `path:line`.
- If a story has 0 CRITICAL, 0 HIGH, and 0 blocking MEDIUM findings, its verdict MUST be `APPROVED`.
- Use `BLOCKED` ONLY for an unresolvable external/architectural blocker that cannot be fixed within this codebase.

## REQUIRED OUTPUT FORMAT (respond in {communication_language}, concise, exact structure)

# Review — {batch.batch_id}

## Veredito por Story

| Story | Veredito | Critical | High | Medium | Resumo |
| :--- | :--- | :-: | :-: | :-: | :--- |
| <story_id> | APPROVED ou CHANGES_REQUESTED ou BLOCKED | 0 | 0 | 0 | <1 frase objetiva> |

(OBRIGATÓRIO: inclua EXATAMENTE UMA linha na tabela acima para CADA story deste lote: {expected_ids}.)

## Achados Verificados

(Se não houver nenhum achado CRITICAL/HIGH/MEDIUM verificado, escreva exatamente: `Nenhum achado CRITICAL, HIGH ou MEDIUM verificado no HEAD.`.)
(Cada `###` desta seção é exatamente um achado aberto, e a tabela conta os mesmos achados. Não use `###` para notas ou verificações.{prior_rule})

Para cada achado:
### [CRITICAL|HIGH|MEDIUM] [<story_id>] Título curto — `caminho/arquivo:linha`
- **Prova no HEAD:** <o que está literalmente no código atual>
- **Impacto:** <falha real em produção / violação de AC / segurança>
- **Correção cirúrgica:** <o que mudar em 1-3 linhas>
{prior_section}"""


def build_integration_review_prompt(
    batch: ReviewBatch,
    *,
    repo_path: str,
    base_sha: str,
    head_sha: str,
    communication_language: str = "Português",
    round_num: int = 1,
    prior_findings: Sequence[ReviewFinding] = (),
    held_back: Sequence[StoryVerdict] = (),
    suite_status_note: str = "",
    extra_rules: str = "",
) -> str:
    """Build the read-only prompt that looks only for defects between stories."""
    commit_range = f"{base_sha}..{head_sha}"
    stories_text = "\n".join(
        f"- `{s.short_id}` (`{s.key}`): spec `{s.story_file}`"
        + (f", merge `{s.merge_sha}`" if s.merge_sha else "")
        for s in batch.stories
    )
    example = json.dumps(
        {
            "stories": {s.short_id: "|".join(_INTEGRATION_VERDICTS) for s in batch.stories},
            "findings": [
                {
                    "severity": "|".join(_INTEGRATION_SEVERITIES),
                    "stories": [s.short_id for s in batch.stories[:2]],
                    "title": "...",
                    "location": "path:line",
                    "evidence": "...",
                    "impact": "...",
                    "fix": "...",
                }
            ],
        },
        indent=2,
        ensure_ascii=False,
    )
    round_section = ""
    if round_num > 1:
        findings_block = _format_prior_findings(prior_findings) or "- (no prior integration finding)"
        if held_back:
            findings_block += (
                "\n\nStories that the previous integration review held back without a finding. "
                "Check each one again:\n"
                + "\n".join(f"- `{v.short_id}`: {v.verdict}" for v in held_back)
            )
        round_section = f"""
## VERIFICATION ROUND #{round_num} FOCUS
Fixes were committed after the previous round. The range above already includes them.

Prior integration findings to verify:
{findings_block}

Report again every prior finding that is still present at HEAD `{head_sha}`. Also check that the fixes did not break a contract between stories.
"""
    elif prior_findings:
        round_section = f"""
## OPEN FINDINGS OF EARLIER REVIEWS
{_format_prior_findings(prior_findings)}

Report again every finding above that is still present at HEAD `{head_sha}`.
"""
    suite_section = f"\n## CURRENT SUITE STATUS\n{suite_status_note}\n" if suite_status_note else ""
    extra_section = f"\n## REPOSITORY-SPECIFIC SAFETY RULES\n{extra_rules.strip()}\n" if extra_rules.strip() else ""

    return f"""You are a senior adversarial code reviewer running the integration pass of a BMAD epic review on repository `{repo_path}` at HEAD `{head_sha}`.
Batch: `{batch.batch_id}` (Round #{round_num})

## STRICT SAFETY & READ-ONLY RULES
{_READ_ONLY_RULES}{extra_section}
## WHAT TO REVIEW
Review the complete change set `{commit_range}`. The diff is not in this prompt. Read it with git:
1. `git diff --stat {commit_range}`
2. `git log --merges --oneline {commit_range}`
3. `git diff {commit_range} -- <path>` for each file that more than one story touches or depends on.

Stories in this run:
{stories_text}
{round_section}{suite_section}
## SCOPE: ONLY DEFECTS BETWEEN STORIES
Other reviewers already check each story against its own acceptance criteria. Do NOT repeat that work. Report a defect only when it comes from the combination of stories, or of a story and code that another story changed:
1. **Contracts:** one story calls an API, function, event, or CLI in a way that another story does not provide.
2. **Schemas:** models, payloads, or types for the same data that diverge.
3. **Migrations:** wrong order, conflicting heads, or a migration that undoes another one.
4. **Routes:** duplicated, shadowed, or missing routes, handlers, or registrations.
5. **Configuration:** environment variables, settings, or flags with different names, defaults, or meanings.
6. **Duplicated logic:** the same rule implemented twice with different behavior.

## NOISE FILTER (CRITICAL)
- Do NOT report style nits, cosmetic preferences, doc wording, or speculative "what-if" issues.
- Report ONLY **CRITICAL**, **HIGH**, and genuinely impactful **MEDIUM** defects that you **verified directly in the files at HEAD `{head_sha}`** with exact `path:line`.
- Every reported finding reopens ALL the stories in its `stories` list. Name each story that must change or be reviewed again, and no other.
- A story that no finding names has the verdict `APPROVED`. A story that a finding names has the verdict `CHANGES_REQUESTED`.
- Use `BLOCKED` ONLY for an unresolvable external/architectural blocker that cannot be fixed within this codebase.

## REQUIRED OUTPUT FORMAT
End your answer with exactly one fenced `json` block, in this shape:

```json
{example}
```

A strict parser reads the block. Any deviation invalidates the whole review:
- `stories` has every story above exactly once, each with ONE of the listed verdicts.
- `findings` has one object per defect, with ONE of the listed severities. Without defects, use `[]`.
- Each finding has all seven keys and no other key. `stories` lists at least one ID from above. The other values are strings, and `title` is not empty.
- Keep the keys, verdicts, and severities in English, exactly as written. Write the free text in {communication_language}.
- In `evidence`, quote what is literally in the code at HEAD, on both sides of the defect.
- The block must be valid JSON: inside a string, escape each double quote, backslash, and line break.
- Do not write any other `json` block in the answer.
- If you cannot read the range `{commit_range}`, do NOT approve: explain the problem and write no `json` block.
"""


def build_batch_fix_prompt(
    *,
    repo_path: str,
    target_branch: str,
    head_sha: str,
    round_num: int,
    findings: Sequence[ReviewFinding],
    stories_to_fix: Sequence[StoryVerdict],
    sprint_status_path: str = "_bmad-output/implementation-artifacts/sprint-status.yaml",
    test_command: str = "",
    suite_failure_output: str = "",
    communication_language: str = "Português",
    extra_rules: str = "",
) -> str:
    """Build a consolidated fix prompt for all verified findings from a review round."""
    story_summary_lines = [
        f"- `{v.short_id}` (`{v.key}`): {v.verdict} (C={v.critical}, H={v.high}, M={v.medium}) — {v.summary}"
        for v in stories_to_fix
    ]
    finding_blocks = []
    for i, f in enumerate(findings, 1):
        finding_blocks.append(
            f"### {i}. [{f.severity}] [{f.story_short_id}] {f.title} — `{f.location}`\n{f.body}"
        )
    findings_text = "\n\n".join(finding_blocks) if finding_blocks else "(Nenhum achado listado — veja a falha da suíte abaixo.)"
    suite_block = (
        f"\n## INTEGRATION TEST SUITE FAILURE TO RESOLVE\n```\n{suite_failure_output[-3000:]}\n```\n"
        if suite_failure_output
        else ""
    )
    test_instruction = (
        f"Rode a suíte completa (`{test_command}`) e confirme 100% verde antes de commitar."
        if test_command
        else "Rode os testes relevantes dos módulos tocados e o linter/type-checker do projeto."
    )
    extra_section = f"\n## REPOSITORY-SPECIFIC SAFETY RULES\n{extra_rules.strip()}\n" if extra_rules.strip() else ""

    return f"""Você é um engenheiro sênior corrigindo achados verificados de um batch code review no repositório `{repo_path}` (branch `{target_branch}`, HEAD `{head_sha}`, rodada #{round_num}).
Comunique-se em {communication_language}.

## REGRAS DE SEGURANÇA (OBRIGATÓRIAS)
- **NÃO edite `{sprint_status_path}`.** A promoção de status é feita pelo orquestrador depois da re-verificação.
- **NUNCA** rode `git add -A`, `git add .`, `git push`, `git reset --hard`, `git checkout --`, ou `git stash`.
- Este repositório pode conter arquivos sujos ou não rastreados de outras sessões: **NUNCA** toque, limpe ou inclua arquivos fora do escopo destas correções.
- Commite APENAS os arquivos que você alterou/criou por nome explícito (`git add <file1> <file2>` e `git commit --only <file1> <file2> -m "..."`).
- **Higiene de credencial:** nunca materialize segredos/senhas/PII real em arquivo ou saída.
- **Higiene de processos em background:** antes de encerrar e imprimir `BATCH_FIX_DONE`, confirme que nenhuma task/processo em background ficou ativo (ex.: `manage_task(action="list")` e `kill` em qualquer task pendente) para o CLI headless finalizar sem travar.
{extra_section}
## STORIES COM CHANGES_REQUESTED
{chr(10).join(story_summary_lines) or '- (nenhuma story; corrija os achados e a falha da suíte listados abaixo)'}

## ACHADOS VERIFICADOS PARA CORRIGIR
{findings_text}
{suite_block}
## PROTOCOLO DE CORREÇÃO
1. Leia cada arquivo citado no HEAD atual e confirme a causa raiz de cada achado.
2. Aplique correções cirúrgicas e completas (nunca use fallback silencioso que mascare erro).
3. Adicione/atualize testes de regressão cobrindo cada achado corrigido.
4. {test_instruction}
5. Rode o linter/type-checker configurado no repositório sobre os arquivos tocados.
6. Confira `git status --porcelain` e commite SOMENTE os arquivos alterados/criados por você com a mensagem:
   `fix(review): resolve batch review round {round_num} findings`
7. Ao final, liste os achados corrigidos, os arquivos commitados, o SHA do commit (`git rev-parse HEAD`) e imprima `BATCH_FIX_DONE`.
"""


# ---------------------------------------------------------------------------
# Strict fail-closed report parser
# ---------------------------------------------------------------------------


_VERDICT_HEADER_RE = re.compile(
    r"^##\s+(?:veredito\s+por\s+story|verdict\s+by\s+story|story\s+verdicts?)\b",
    re.I,
)
_FINDING_HEADING_RE = re.compile(
    r"^###\s+\[?(CRITICAL|HIGH|MEDIUM)\]?\s+\[?([A-Za-z0-9_.-]+)\]?\s+(.+?)(?:\s+[—–-]\s+`?([^`\n]+?)`?)?\s*$",
    re.I,
)


_FINDINGS_HEADER_RE = re.compile(
    r"^##\s+(?:achados(?:\s+verificados\b|\s*:?\s*$)|verified\s+findings\b|findings\b)", re.I
)
# The section that verifies earlier findings. The prompt says that a finding which is
# still open goes to the findings section.
_PRIOR_HEADER_RE = re.compile(
    r"^##\s+(?!.*\b(?:abert[oa]s?|open|pendentes?|pending)\b)"
    r".*\b(?:anterior(?:es)?|prior|previous|(?:fix|corre[cç][aã]o|rodada|round)\s+\(?(?:round|rodada)?\s*\d+)\b",
    re.I,
)
_SEVERITY = r"(?:CRITICAL|BLOCKER|HIGH|MEDIUM|CR[IÍ]TIC[OA]|ALT[OA]|M[EÉ]DI[OA])"
_STORY_ID = r"`?\d[\w.]*-\w[\w.-]*`?"
# What can come before the severity: heading, list, table and symbol marks, the word
# "finding", and the story.
_LINE_MARKS_RE = re.compile(r"^(?:#{1,6}\s+|[-*+]\s+|\[[ xX]\]\s+|\d+[.)]\s+|[a-z]\)\s+|\|\s*|[^\w\s\[\]()`'\"<>|#*+-]+\s*)*")
_FINDING_LABEL = (
    r"(?:(?:(?:achado|finding|issue|bug|defeito|problema)\b\s*#?[A-Za-z]?\d*|[A-Za-z]{1,2}-?\d+"
    r"|severity|severidade)\s*[:.)—–-]?\s*)?"
)
# A severity in brackets, or a severity with a delimiter or a story beside it. Prose
# such as "HIGH is the log level" or "High availability" has none of them.
_FINDING_START_RE = re.compile(
    rf"^{_FINDING_LABEL}(?:"
    rf"(?:\[?{_STORY_ID}\]?\s*[:,—–-]?\s*)?[\[(]\s*`?{_SEVERITY}`?\s*(?:[^\w\s\])][^\])]*)?[\])]"
    rf"|\[?(?:story\s+)?{_STORY_ID}\]?\s*[:,|—–-]?\s*{_SEVERITY}\b"
    rf"|{_SEVERITY}(?:\s*[:—–(\[]|\s+-\s|\s+{_STORY_ID})"
    r")",
    re.I,
)
# A heading can have no delimiter: "### HIGH Leak in the log".
_FINDING_START_HEADING_RE = re.compile(
    rf"^{_SEVERITY}\s+(?!(?i:findings?|achados?|issues?|severity|severidade)\b)\w"
)
# "### Leak in the log [HIGH]": the severity is after the title.
_FINDING_END_HEADING_RE = re.compile(rf"[\[(]\s*{_SEVERITY}\s*[\])]", re.I)
_PRIOR_WORD_RE = re.compile(r"\b(?:anterior(?:es)?|prior|previous)\b", re.I)
# "- **HIGH** leak in the log", and not "- **HIGH** is the log level".
_FINDING_BOLD_RE = re.compile(
    rf"^(?:[-+*]|\d+[.)])\s+\*\*{_SEVERITY}\*\*\s+(?!(?:é|is|are|was|era|são|significa|means)\b)\w", re.I
)
# A finding can have its severity in a field below the title.
_SEVERITY_FIELD_RE = re.compile(
    rf"^(?:[-+*]\s+)?\**(?:severity|severidade)\**\s*[:=]\s*\**\s*[\[(`]?{_SEVERITY}\b", re.I
)
# "HIGH: 0" and "HIGH: none" count findings, they are not findings.
_FINDING_TALLY_RE = re.compile(
    rf"^[\[(]?{_SEVERITY}[\])]?[\s:—–(-]*(?:\d+|none|nenhum[a]?|n/a|(?:no|sem)(?=\s))?"
    rf"(?:\s*(?:open|verified|findings?|defects?|achados?|defeitos?))*[\s).;,|]*(?:$|{_SEVERITY}\b)",
    re.I,
)
_FIXED = r"(?:FIXED|RESOLVED|ADDRESSED|CORRIGID[OA]S?|RESOLVID[OA]S?|SANAD[OA]S?)"
# The status of a finding: right after a delimiter, and not the start of other text,
# as in "timeout: fixed value ignores the setting".
_FIXED_LEAD = r"(?:(?:confirmed|confirmad[oa]|verified|verificad[oa]|now|already|j[áa]|fully|totalmente)\s+)?"
_FIXED_PLACE = r"\s*(?:at|in|on|by|em|no|na|nos|nas|por|pel[oa]|via)\s+"
_FIXED_RE = re.compile(
    rf"(?:[:—–|()\]✅]|\s-)\s*{_FIXED_LEAD}{_FIXED}(?:(?=\s*(?:$|[.,;:!()|\]—–`✅]))"
    # After a preposition, only evidence: "resolved by the wrong tenant" is an open finding.
    rf"|(?={_FIXED_PLACE}(?:(?:the|o|a|this|este|esta)\s+)?"
    r"(?:[`(]|HEAD\b|commits?\b|rounds?\b|rodadas?\b|[0-9a-f]{7,40}\b|[\w./-]+\.\w+|[\w.-]+/[\w./-]+)))"
    # "— Fixed on both sides: `a.py:1`"
    rf"|[—–]\s*{_FIXED_LEAD}{_FIXED}(?={_FIXED_PLACE}[^`]*:\s*`)",
    re.I,
)
_NOT_FIXED_RE = re.compile(
    rf"\b(?:n[ãa]o|not|never|nunca|ainda|still|yet|partial\w*|parcial\w*)\s+(?:\w+\s+){{0,2}}?{_FIXED}"
    r"|\b(?:still|ainda|remains?|continua)\s+(?:est[áa]\s+)?(?:open|present|broken|abert[oa]|presente)"
    rf"|\b{_FIXED}\b[^.]{{0,60}}\b(?:only|apenas|só|somente|mas|but|except|exceto|partial\w*|parcial\w*|volta)\b",
    re.I,
)
_FENCE_RE = re.compile(r"^(`{3,}|~{3,})(.*)$")


def _is_unread_finding(line: str) -> bool:
    """True when ``line`` starts like a finding and does not say that it is fixed.

    The caller already knows that the line is not a finding heading of the format.
    """
    text = line.strip()
    marks = _LINE_MARKS_RE.match(text).group(0)
    text = text[len(marks):].replace("*", "").strip()
    starts = (
        _FINDING_START_RE.match(text)
        or _FINDING_BOLD_RE.match(line.strip())
        or (
            "#" in marks
            and (
                _FINDING_START_HEADING_RE.match(text)
                or (_FINDING_END_HEADING_RE.search(text) and not _PRIOR_WORD_RE.search(text))
            )
        )
    )
    if not starts or _FINDING_TALLY_RE.match(text):
        return False
    if line.expandtabs(4).startswith("    ") and text[0] not in "[(":
        return False  # indented code
    return not _FIXED_RE.search(text) or bool(_NOT_FIXED_RE.search(text))


def _clean_cell(cell: str) -> str:
    return cell.strip().strip("`").strip("*").strip()


def _parse_int_cell(cell: str) -> int:
    m = re.search(r"\d+", _clean_cell(cell))
    return int(m.group(0)) if m else 0


def _match_story_token(
    token: str,
    stories_by_key: dict[str, StoryReviewInput],
    stories_by_short: dict[str, StoryReviewInput],
) -> StoryReviewInput | None:
    norm = _clean_cell(token).lower()
    if not norm:
        return None
    if norm in stories_by_key:
        return stories_by_key[norm]
    if norm in stories_by_short:
        return stories_by_short[norm]
    # Handle cells like "111-2 (111-2-tabela)" or "Story 111-2"
    for part in re.findall(r"[A-Za-z0-9]+(?:-[A-Za-z0-9]+)+", norm):
        if part in stories_by_key:
            return stories_by_key[part]
        if part in stories_by_short:
            return stories_by_short[part]
    return None


def parse_batch_review_report(
    markdown: str,
    batch: ReviewBatch,
    *,
    provider: str = "",
    model: str = "",
    round_num: int = 1,
) -> ParsedBatchReport:
    """Parse ``## Veredito por Story`` and ``## Achados Verificados`` fail-closed.

    ``unread_findings`` makes the report invalid. It gets each line that starts like an
    open finding and has another format, and each story with more findings in the table
    than in the text. Notes, fixed findings and quoted code are not findings.

    A reviewer can rename the findings section, so every line counts, except the rows of
    the verdict table and the section that verifies earlier findings.
    """
    stories_by_key = {s.key.lower(): s for s in batch.stories}
    stories_by_short = {s.short_id.lower(): s for s in batch.stories}

    lines = markdown.splitlines()
    table_found = False
    in_verdict_section = False
    in_prior_section = False
    title_seen = False  # a heading came after the last finding that was read

    raw_verdicts: dict[str, StoryVerdict] = {}
    findings: list[ReviewFinding] = []
    warnings: list[str] = []

    current_finding_header: tuple[str, StoryReviewInput, str, str] | None = None
    current_finding_body: list[str] = []
    unread: list[str] = []
    fence = ""  # the open code fence of the findings section
    unread_in_fence: list[str] = []  # counts only if that fence never closes

    def _close_findings() -> None:
        """Without its closing fence, the rest of the section was not code."""
        nonlocal fence
        if fence:
            unread.extend(unread_in_fence)
        fence = ""
        unread_in_fence.clear()

    def _flush_finding() -> None:
        nonlocal current_finding_header, current_finding_body
        if current_finding_header is not None:
            sev, story, title, location = current_finding_header
            findings.append(
                ReviewFinding(
                    severity=sev,
                    story_key=story.key,
                    story_short_id=story.short_id,
                    title=title,
                    location=location,
                    body="\n".join(current_finding_body).strip(),
                    batch_id=batch.batch_id,
                    round_num=round_num,
                )
            )
        current_finding_header = None
        current_finding_body = []

    for line in lines:
        stripped = line.strip()
        if _VERDICT_HEADER_RE.match(stripped):
            _flush_finding()
            _close_findings()
            table_found = True
            in_verdict_section = True
            in_prior_section = False
            continue
        if _FINDINGS_HEADER_RE.match(stripped):
            _flush_finding()
            _close_findings()
            in_verdict_section = False
            in_prior_section = False
            continue
        if stripped.startswith("## ") and not fence and not _is_unread_finding(line):
            _flush_finding()
            _close_findings()
            in_verdict_section = False
            in_prior_section = bool(_PRIOR_HEADER_RE.match(stripped))
            title_seen = True
            continue
        if in_prior_section:
            if _is_unread_finding(line) and _NOT_FIXED_RE.search(line):
                unread.append(stripped)
            continue

        cells = [c.strip() for c in stripped.strip("|").split("|")]
        if (
            in_verdict_section
            and not fence
            and stripped.startswith("|")
            and stripped.endswith("|")
            and len(cells) >= 5
        ):
            first_clean = _clean_cell(cells[0]).lower()
            if first_clean in ("story", "história", "historia") or set(first_clean) <= {"-", ":", " "}:
                continue
            story = _match_story_token(cells[0], stories_by_key, stories_by_short)
            if story is None:
                warnings.append(f"unmatched story row in {batch.batch_id}: {cells[0]!r}")
                continue
            raw_v = _clean_cell(cells[1]).upper().replace(" ", "_")
            if raw_v not in ("APPROVED", "CHANGES_REQUESTED", "BLOCKED"):
                warnings.append(f"unrecognized verdict {cells[1]!r} for {story.key}; fail-closed as ERROR")
                raw_v = "ERROR"
            crit = _parse_int_cell(cells[2])
            high = _parse_int_cell(cells[3])
            med = _parse_int_cell(cells[4])
            summary = cells[5].strip() if len(cells) >= 6 else ""
            if raw_v == "APPROVED" and (crit > 0 or high > 0):
                warnings.append(
                    f"{story.key} marked APPROVED with C={crit}/H={high}; overridden to CHANGES_REQUESTED"
                )
                raw_v = "CHANGES_REQUESTED"
            raw_verdicts[story.key] = StoryVerdict(
                key=story.key,
                short_id=story.short_id,
                verdict=raw_v,
                critical=crit,
                high=high,
                medium=med,
                summary=summary,
                batch_id=batch.batch_id,
                provider=provider,
                model=model,
                round_num=round_num,
            )

        else:
            fm = _FINDING_HEADING_RE.match(stripped)
            if fm:
                _flush_finding()
                sev = fm.group(1).upper()
                story_tok = fm.group(2)
                title = fm.group(3).strip()
                loc = (fm.group(4) or "").strip()
                story = _match_story_token(story_tok, stories_by_key, stories_by_short)
                if story is None and len(batch.stories) == 1:
                    story = batch.stories[0]
                if story is not None:
                    # A finding is never lost: it counts also inside a fence, which was
                    # then left open by the text before it.
                    _close_findings()
                    title_seen = False
                    current_finding_header = (sev, story, title, loc)
                    current_finding_body = []
                else:
                    warnings.append(f"finding heading references unknown story {story_tok!r}")
                    if _is_unread_finding(line):
                        (unread_in_fence if fence else unread).append(stripped)
                continue
            mark = _FENCE_RE.match(stripped)
            if fence:
                closes = mark and mark[1].startswith(fence) and not mark[2].strip()
                if closes:
                    fence = ""
                    unread_in_fence.clear()
                elif _is_unread_finding(line):
                    unread_in_fence.append(stripped)
            elif mark and not (mark[1][0] == "`" and "`" in mark[2]):  # "```x = 1```" is one line
                fence = mark[1]
            elif _is_unread_finding(line):
                unread.append(stripped)
            elif (current_finding_header is None or title_seen) and _SEVERITY_FIELD_RE.match(stripped):
                unread.append(stripped)
            elif stripped.startswith("#"):
                title_seen = True
            if current_finding_header is not None:
                current_finding_body.append(line)

    _flush_finding()
    _close_findings()
    # The severities can differ: the table then disagrees with the text, but no finding is lost.
    for k, v in raw_verdicts.items():
        counted, read = v.critical + v.high + v.medium, sum(f.story_key == k for f in findings)
        if counted > read:
            unread.append(f"{v.short_id}: the table counts {counted} findings, the text has {read}")
    warnings.extend(f"unreadable finding in {batch.batch_id}: {text:.160}" for text in unread)

    # Cross-check: any CRITICAL/HIGH finding heading overrides an accidental APPROVED row.
    blocking_by_story: dict[str, tuple[int, int]] = {}
    for f in findings:
        c, h = blocking_by_story.get(f.story_key, (0, 0))
        if f.severity == "CRITICAL":
            c += 1
        elif f.severity == "HIGH":
            h += 1
        blocking_by_story[f.story_key] = (c, h)

    for k, (fc, fh) in blocking_by_story.items():
        if k in raw_verdicts and (fc > 0 or fh > 0):
            v = raw_verdicts[k]
            if v.verdict == "APPROVED" or v.critical < fc or v.high < fh:
                new_verdict = "CHANGES_REQUESTED" if v.verdict == "APPROVED" else v.verdict
                if v.verdict == "APPROVED":
                    warnings.append(
                        f"{k} had verified CRITICAL/HIGH findings in body; overridden to CHANGES_REQUESTED"
                    )
                raw_verdicts[k] = StoryVerdict(
                    key=v.key,
                    short_id=v.short_id,
                    verdict=new_verdict,
                    critical=max(v.critical, fc),
                    high=max(v.high, fh),
                    medium=v.medium,
                    summary=v.summary,
                    batch_id=v.batch_id,
                    provider=v.provider,
                    model=v.model,
                    round_num=v.round_num,
                )

    missing_keys: list[str] = []
    for s in batch.stories:
        if s.key not in raw_verdicts:
            missing_keys.append(s.key)
            raw_verdicts[s.key] = StoryVerdict(
                key=s.key,
                short_id=s.short_id,
                verdict="MISSING",
                critical=0,
                high=0,
                medium=0,
                summary=f"Story omitida na tabela de veredito do lote {batch.batch_id}",
                batch_id=batch.batch_id,
                provider=provider,
                model=model,
                round_num=round_num,
            )

    return ParsedBatchReport(
        table_found=table_found,
        verdicts=raw_verdicts,
        findings=tuple(findings),
        missing_keys=tuple(missing_keys),
        warnings=tuple(warnings),
        unread_findings=tuple(unread),
    )


_INTEGRATION_VERDICTS = ("APPROVED", "CHANGES_REQUESTED", "BLOCKED")
_INTEGRATION_SEVERITIES = ("CRITICAL", "HIGH", "MEDIUM")
_FINDING_TEXT_KEYS = ("title", "location", "evidence", "impact", "fix")
# Finds an opening of a JSON block at any position in a line, also in styles that
# the parser rejects, so that a second block never goes unnoticed.
_JSON_FENCE_RE = re.compile(r"(?:```|~~~)\s*json", re.I)


def _require(condition: bool, reason: str) -> None:
    if not condition:
        raise ValueError(reason)


def _unique_keys(pairs: list[tuple[str, Any]]) -> dict[str, Any]:
    result = dict(pairs)
    _require(len(result) == len(pairs), f"duplicate key in {[k for k, _ in pairs]!r:.120}")
    return result


def _require_keys(value: Any, keys: Iterable[str], where: str) -> None:
    _require(isinstance(value, dict), f"{where} is not an object")
    wrong = sorted(set(value) ^ set(keys))
    _require(not wrong, f"{where} has missing or unknown keys {wrong!r:.120}")


def _load_integration_json(markdown: str) -> Any:
    # Not splitlines(): a JSON string may hold other line separators, such as U+2028.
    lines = [line.strip() for line in markdown.split("\n")]
    block: list[str] = []
    outside = lines
    if "```json" in lines:
        start = lines.index("```json")
        _require("```" in lines[start:], "the ```json block is not closed")
        end = lines.index("```", start)
        block, outside = lines[start + 1 : end], lines[:start] + lines[end + 1 :]
    # A fence inside the block is text of a JSON string, so only the others count.
    others = sum(len(_JSON_FENCE_RE.findall(line)) for line in outside)
    found = others + (outside is not lines)
    _require(found == 1, f"expected exactly one ```json block, found {found}")
    _require(not others, "the ```json fence is not alone on its line")
    try:
        data = json.loads("\n".join(block), object_pairs_hook=_unique_keys)
        json.dumps(data, ensure_ascii=False).encode("utf-8")
    except RecursionError:
        raise ValueError("the JSON is nested too deeply") from None
    except UnicodeEncodeError:
        raise ValueError("the JSON has text that cannot be encoded as UTF-8") from None
    return data


def parse_integration_report(
    markdown: str,
    batch: ReviewBatch,
    *,
    provider: str = "",
    model: str = "",
    round_num: int = 1,
) -> ParsedBatchReport:
    """Parse the JSON block of the integration pass, fail-closed.

    Any deviation from the format of the prompt makes the report invalid:
    ``table_found`` is false and ``warnings`` has the reason. In a valid report,
    a finding reopens every approved story that it names.
    """
    short_ids = {s.key: s.short_id for s in batch.stories}
    by_id = {i: s.key for s in batch.stories for i in (s.short_id, s.key)}
    verdict_of: dict[str, str] = {}
    findings: list[ReviewFinding] = []
    try:
        data = _load_integration_json(markdown)
        _require_keys(data, ("stories", "findings"), "the root")
        _require(isinstance(data["stories"], dict), "`stories` is not an object")
        for story_id, verdict in data["stories"].items():
            key = by_id.get(story_id)
            _require(key is not None, f"`stories` has the unknown story {story_id!r:.80}")
            _require(key not in verdict_of, f"`stories` has {key} twice")
            _require(verdict in _INTEGRATION_VERDICTS, f"{key} has the unknown verdict {verdict!r:.80}")
            verdict_of[key] = verdict
        missing = [k for k in short_ids if k not in verdict_of]
        _require(not missing, f"`stories` omits {missing!r:.120}")

        _require(isinstance(data["findings"], list), "`findings` is not a list")
        for number, raw in enumerate(data["findings"], 1):
            where = f"finding {number}"
            _require_keys(raw, ("severity", "stories", *_FINDING_TEXT_KEYS), where)
            severity, named = raw["severity"], raw["stories"]
            _require(
                severity in _INTEGRATION_SEVERITIES, f"{where} has the unknown severity {severity!r:.80}"
            )
            _require(isinstance(named, list) and bool(named), f"{where} names no story")
            unknown = [i for i in named if not isinstance(i, str) or i not in by_id]
            _require(not unknown, f"{where} names unknown stories {unknown!r:.80}")
            for name in _FINDING_TEXT_KEYS:
                _require(isinstance(raw[name], str), f"{where}: `{name}` is not a string")
            title = " ".join(raw["title"].split())
            _require(bool(title), f"{where} has an empty title")
            involved = tuple(dict.fromkeys(by_id[i] for i in named))
            # The next prompts cut a long body, so the long evidence goes last.
            fields = (
                ("Stories envolvidas", ", ".join(short_ids[k] for k in involved)),
                ("Impacto", raw["impact"]),
                ("Correção cirúrgica", raw["fix"]),
                ("Prova no HEAD", raw["evidence"]),
            )
            findings.append(
                ReviewFinding(
                    severity=severity,
                    story_key=involved[0],
                    story_short_id=short_ids[involved[0]],
                    title=title,
                    location=" ".join(raw["location"].split()),
                    body="\n".join(
                        f"- **{label}:** " + text.strip().replace("\n", "\n  ")
                        for label, text in fields
                    ),
                    batch_id=batch.batch_id,
                    round_num=round_num,
                    involved_keys=involved,
                )
            )
    except ValueError as exc:
        return ParsedBatchReport(False, {}, (), tuple(short_ids), (str(exc),))

    verdicts: dict[str, StoryVerdict] = {}
    for key, short_id in short_ids.items():
        own = [f for f in findings if key in f.involved_keys]
        verdict = verdict_of[key]
        if own and verdict == "APPROVED":
            verdict = "CHANGES_REQUESTED"
        titles = "; ".join(f.title for f in own)
        verdicts[key] = StoryVerdict(
            key=key,
            short_id=short_id,
            verdict=verdict,
            critical=sum(f.severity == "CRITICAL" for f in own),
            high=sum(f.severity == "HIGH" for f in own),
            medium=sum(f.severity == "MEDIUM" for f in own),
            summary=f"Passe de integração: {titles or 'nenhum achado cita esta story'}",
            batch_id=batch.batch_id,
            provider=provider,
            model=model,
            round_num=round_num,
        )
    return ParsedBatchReport(True, verdicts, tuple(findings), ())


def combine_verdicts(
    batch: Mapping[str, StoryVerdict],
    integration: Mapping[str, StoryVerdict],
) -> dict[str, StoryVerdict]:
    """Keep the more severe verdict of each story that a batch reviewed."""
    return {
        key: min(
            [verdict, *([integration[key]] if key in integration else [])],
            key=lambda v: _VERDICT_SEVERITY.index(v.verdict),
        )
        for key, verdict in batch.items()
    }


# ---------------------------------------------------------------------------
# Provider subprocess execution (read-only reviewers + fix agent)
# ---------------------------------------------------------------------------


def build_review_command(spec: ProviderSpec, codex_out_path: Path | None = None) -> list[str]:
    """Construct a read-only CLI command for ``agy``, ``claude``, or ``codex`` (or any wrapper)."""
    exe = os.path.expanduser(spec.executable)
    if spec.harness == "claude":
        cmd = [
            exe,
            "-p",
            "--model",
            spec.model,
            "--output-format",
            "stream-json",
            "--verbose",
            "--no-session-persistence",
            "--disallowedTools",
            "Edit",
            "Write",
            "NotebookEdit",
            "--dangerously-skip-permissions",
        ]
        if spec.effort:
            cmd[4:4] = ["--effort", spec.effort]
        return cmd

    if spec.harness == "codex":
        sandbox = (
            spec.sandbox or os.environ.get("TEA_CODEX_REVIEW_SANDBOX", "") or "read-only"
        ).strip()
        cmd = [exe, "exec"]
        if sandbox.lower() not in ("none", "default", "config"):
            cmd.extend(["-s", sandbox])
        cmd.extend(["-c", f"model={spec.model}"])
        if spec.effort:
            cmd.extend(["-c", f"model_reasoning_effort={spec.effort}"])
        if codex_out_path is not None:
            cmd.extend(["-o", str(codex_out_path)])
        cmd.append("-")
        return cmd

    if spec.harness == "agy":
        cmd = [
            exe,
            "--dangerously-skip-permissions",
            "--disable-slash-commands",
            "--input-format",
            "text",
            "--output-format",
            "text",
            "--model",
            spec.model,
        ]
        if spec.effort:
            cmd.extend(["--effort", spec.effort])
        return cmd

    raise ValueError(f"Unsupported review harness: {spec.harness!r}")


def build_fix_command(
    harness: str,
    model: str,
    effort: str = "",
    command: str = "",
) -> list[str]:
    """Construct a write-capable CLI command for the consolidated fix agent."""
    spec = resolve_harness(harness, command=command, field_name="fix_harness")
    h = spec.family
    exe = os.path.expanduser(spec.command)
    m = model.strip() or DEFAULT_FIX_MODELS[h]
    eff = effort.strip() or DEFAULT_FIX_EFFORT[h]

    if h == "agy":
        cmd = [
            exe,
            "--dangerously-skip-permissions",
            "--disable-slash-commands",
            "--input-format",
            "text",
            "--output-format",
            "text",
            "--model",
            m,
        ]
        if eff:
            cmd.extend(["--effort", eff])
        return cmd

    if h == "claude":
        cmd = [
            exe,
            "-p",
            "--model",
            m,
            "--output-format",
            "stream-json",
            "--verbose",
            "--no-session-persistence",
            "--dangerously-skip-permissions",
        ]
        if eff:
            cmd[4:4] = ["--effort", eff]
        return cmd

    # codex
    cmd = [
        exe,
        "--yolo",
        "exec",
        "-c",
        f"model={m}",
    ]
    if eff:
        cmd.extend(["-c", f"model_reasoning_effort={eff}"])
    cmd.append("-")
    return cmd


ReviewRunner = Callable[[ProviderSpec, str, Path, str, int], tuple[int, str, str]]
FixRunner = Callable[[str, str, str, Path, int], tuple[int, str, str]]


def _run_cli_with_process_group(
    cmd: Sequence[str],
    *,
    prompt: str,
    cwd: Path,
    timeout: float,
    idle_timeout: float | None = None,
    pipe_drain_grace: float = 2.0,
) -> tuple[int, str, str]:
    """Run a CLI subprocess in its own process group with idle & orphan-pipe guards.

    Raises ``subprocess.TimeoutExpired`` when either ``timeout`` or ``idle_timeout``
    elapses, after terminating the entire process group so leaked grandchildren
    never keep pipes open or outlive the runner.
    """
    import selectors
    import time

    from the_edge_agent.actions.llm_actions import (
        _close_proc_pipes,
        _terminate_process_group,
    )

    started_new_session = os.name != "nt"
    popen_kwargs: dict[str, Any] = {
        "stdin": subprocess.PIPE,
        "stdout": subprocess.PIPE,
        "stderr": subprocess.PIPE,
        "cwd": str(cwd),
        "text": True,
    }
    if started_new_session:
        popen_kwargs["start_new_session"] = True

    proc = subprocess.Popen(list(cmd), **popen_kwargs)
    effective_idle = (
        float(idle_timeout)
        if idle_timeout is not None and float(idle_timeout) > 0
        else None
    )
    drain_grace = max(0.05, float(pipe_drain_grace))

    sel = selectors.DefaultSelector()
    stdout_chunks: list[str] = []
    stderr_chunks: list[str] = []
    try:
        assert proc.stdout is not None and proc.stderr is not None
        sel.register(proc.stdout, selectors.EVENT_READ, "stdout")
        sel.register(proc.stderr, selectors.EVENT_READ, "stderr")

        stdin_bytes = prompt.encode("utf-8")
        stdin_offset = 0
        stdin_done = proc.stdin is None
        if proc.stdin is not None:
            if not stdin_bytes:
                try:
                    proc.stdin.close()
                except Exception:
                    pass
                stdin_done = True
            else:
                sel.register(proc.stdin, selectors.EVENT_WRITE, "stdin")

        select_timeout = 1.0
        if effective_idle is not None:
            select_timeout = min(select_timeout, effective_idle / 4.0)
        select_timeout = min(select_timeout, drain_grace / 2.0)
        if timeout < 4.0:
            select_timeout = min(select_timeout, timeout / 4.0)
        select_timeout = max(0.02, select_timeout)

        start = time.monotonic()
        last_activity = start
        child_exited_at: float | None = None

        while sel.get_map():
            now = time.monotonic()
            if now - start > timeout:
                raise subprocess.TimeoutExpired(
                    list(cmd),
                    timeout,
                    output="".join(stdout_chunks),
                    stderr="".join(stderr_chunks),
                )
            if (
                stdin_done
                and effective_idle is not None
                and now - last_activity >= effective_idle
            ):
                raise subprocess.TimeoutExpired(
                    list(cmd),
                    effective_idle,
                    output="".join(stdout_chunks),
                    stderr=(
                        "".join(stderr_chunks)
                        + f"\nidle-timed out after {effective_idle:g}s with no output"
                    ).strip(),
                )
            if child_exited_at is not None and now - child_exited_at >= drain_grace:
                for key, _ in sel.select(timeout=0):
                    if key.data in ("stdout", "stderr"):
                        data = os.read(key.fileobj.fileno(), 4096)
                        if data:
                            chunk = data.decode("utf-8", errors="replace")
                            if key.data == "stdout":
                                stdout_chunks.append(chunk)
                            else:
                                stderr_chunks.append(chunk)
                break

            events = sel.select(timeout=select_timeout)
            for key, _ in events:
                if key.data == "stdin":
                    if stdin_offset >= len(stdin_bytes):
                        sel.unregister(key.fileobj)
                        try:
                            key.fileobj.close()
                        except Exception:
                            pass
                        stdin_done = True
                        continue
                    try:
                        n = os.write(
                            key.fileobj.fileno(),
                            stdin_bytes[stdin_offset:stdin_offset + 65536],
                        )
                    except BrokenPipeError:
                        sel.unregister(key.fileobj)
                        try:
                            key.fileobj.close()
                        except Exception:
                            pass
                        stdin_done = True
                        continue
                    if n > 0:
                        last_activity = time.monotonic()
                    stdin_offset += n
                    if stdin_offset >= len(stdin_bytes):
                        sel.unregister(key.fileobj)
                        try:
                            key.fileobj.close()
                        except Exception:
                            pass
                        stdin_done = True
                    continue
                data = os.read(key.fileobj.fileno(), 4096)
                if not data:
                    sel.unregister(key.fileobj)
                    continue
                last_activity = time.monotonic()
                chunk = data.decode("utf-8", errors="replace")
                if key.data == "stdout":
                    stdout_chunks.append(chunk)
                else:
                    stderr_chunks.append(chunk)

            if child_exited_at is None and proc.poll() is not None:
                child_exited_at = time.monotonic()
    except subprocess.TimeoutExpired:
        _close_proc_pipes(proc)
        _terminate_process_group(proc, started_new_session=started_new_session)
        try:
            proc.wait(timeout=2)
        except Exception:
            pass
        raise
    finally:
        sel.close()

    _close_proc_pipes(proc)
    try:
        proc.wait(timeout=5)
    except subprocess.TimeoutExpired:
        _terminate_process_group(proc, started_new_session=started_new_session)
        proc.wait(timeout=2)
    _terminate_process_group(
        proc,
        started_new_session=started_new_session,
        kill_proc_fallback=False,
    )
    return proc.returncode, "".join(stdout_chunks).strip(), "".join(stderr_chunks)


def _run_provider_cli(
    cmd: Sequence[str], *, prompt: str, cwd: Path, timeout: float, idle_timeout: float
) -> tuple[int, str, str]:
    """Run a provider CLI and return its final text.

    ``claude -p`` with text output prints nothing until it ends, so ``idle_timeout``
    kills a healthy agent. With ``stream-json`` each event is activity, and the last
    ``result`` event holds the text that the caller parses.
    """
    rc, stdout, stderr = _run_cli_with_process_group(
        cmd, prompt=prompt, cwd=cwd, timeout=timeout, idle_timeout=idle_timeout
    )
    if "stream-json" not in cmd:
        return rc, stdout, stderr

    from the_edge_agent.actions.llm_actions import _claude_stream_outcome

    result, error = _claude_stream_outcome(stdout)
    if result is None or error:
        return rc or 1, "", f"{stderr}\n{error}".strip()
    return rc, str(result.get("result") or "").strip(), stderr


def _timeout_detail(exc: subprocess.TimeoutExpired) -> str:
    """Name the limit that ended the process: the total one or the silence one."""
    silent = "idle-timed out" in str(exc.stderr or "")
    return f"{exc.timeout:g}s" + (" with no output" if silent else "")


def default_review_runner(
    spec: ProviderSpec,
    prompt: str,
    repo_path: Path,
    batch_id: str,
    attempt: int,
    round_dir: Path | None = None,
) -> tuple[int, str, str]:
    tmp_out: Path | None = None
    if spec.harness == "codex" and round_dir is not None:
        tmp_out = round_dir / f"{batch_id}.codex.attempt{attempt}.md"
        if tmp_out.exists():
            tmp_out.unlink()
    cmd = build_review_command(spec, codex_out_path=tmp_out)
    rc, stdout, stderr = _run_provider_cli(
        cmd,
        prompt=prompt,
        cwd=repo_path,
        timeout=spec.timeout,
        idle_timeout=min(spec.timeout, 1200),
    )
    if tmp_out is not None and tmp_out.exists():
        stdout = tmp_out.read_text(encoding="utf-8", errors="replace").strip()
    return rc, stdout, stderr


def default_fix_runner(
    harness: str,
    model: str,
    prompt: str,
    repo_path: Path,
    timeout: int,
    command: str = "",
) -> tuple[int, str, str]:
    cmd = build_fix_command(harness, model, command=command)
    return _run_provider_cli(
        cmd,
        prompt=prompt,
        cwd=repo_path,
        timeout=timeout,
        idle_timeout=min(timeout, 1500),
    )


# ---------------------------------------------------------------------------
# Round execution with fallback & resumable cache
# ---------------------------------------------------------------------------


def _write_json_atomic(path: Path, payload: dict) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_suffix(path.suffix + ".tmp")
    tmp.write_text(json.dumps(payload, indent=2, ensure_ascii=False), encoding="utf-8")
    tmp.replace(path)


def _provider_attempt_order(
    batch: ReviewBatch,
    pools: Sequence[ProviderSpec],
    fallbacks: Sequence[ProviderSpec],
) -> list[ProviderSpec]:
    ordered: list[ProviderSpec] = []
    if pools:
        start = batch.primary_provider_idx % len(pools)
        for i in range(len(pools)):
            ordered.append(pools[(start + i) % len(pools)])
    for fb in fallbacks:
        if not any(p.identity() == fb.identity() for p in ordered):
            ordered.append(fb)
    return ordered


# Ends the header of a report whose round left the tree unchanged. Reports of older
# versions do not have it: they were stored before that check.
_TREE_CHECKED = " tree=unchanged -->"


def settle_round_reports(round_dir: Path, batch_ids: Iterable[str], *, mutated: bool) -> None:
    """Make the reports of a finished round reusable, or none of them after a mutation.

    ``run_review_round`` stores each new answer as ``<batch>.unchecked.md``, which no
    review reads. So an answer is not reusable if the process dies before this call.
    After a mutation, every report of the round, reused ones included, stays only as
    ``<batch>.rejected.md`` for the user.
    """
    for batch_id in batch_ids:
        final = round_dir / f"{batch_id}.md"
        unchecked = round_dir / f"{batch_id}.unchecked.md"
        if mutated:
            source = unchecked if unchecked.exists() else final
            if source.exists():
                source.replace(round_dir / f"{batch_id}.rejected.md")
            final.unlink(missing_ok=True)
        elif unchecked.exists():
            text = unchecked.read_text(encoding="utf-8").replace(" -->", _TREE_CHECKED, 1)
            unchecked.write_text(text, encoding="utf-8")
            unchecked.replace(final)


def _cached_header_matches(text: str, head_sha: str) -> tuple[bool, str, str]:
    m = re.match(
        r"<!--\s*reviewed_by=(\S+)\s+model=(\S+)\s+head=(\S+)\s+round=(\d+)\s+tree=unchanged\s*-->",
        text.lstrip(),
    )
    if not m:
        return False, "", ""
    return m.group(3) == head_sha, m.group(1), m.group(2)


def run_review_round(
    *,
    batches: Sequence[ReviewBatch],
    config: BatchReviewConfig,
    head_sha: str,
    round_num: int,
    round_dir: Path,
    prior_findings: Sequence[ReviewFinding] = (),
    fix_commit_range: str = "",
    suite_status_note: str = "",
    review_runner: ReviewRunner | None = None,
    retry_delay_seconds: float = 2.0,
    integration_batch: ReviewBatch | None = None,
    integration_base: str = "",
    integration_held_back: Sequence[StoryVerdict] = (),
    tree_key: str = "",
) -> tuple[
    dict[str, dict], dict[str, StoryVerdict], list[ReviewFinding], ParsedBatchReport | None
]:
    """Execute all review batches for one round in parallel with fallback.

    ``integration_batch`` runs beside the batches. Its report is the last item of
    the result and never enters the batch verdicts or findings. It is ``None``
    when the pass did not run or failed in every provider.

    The caller must compare the tree and then call ``settle_round_reports``. Until
    then, no new report is reusable.
    """
    round_dir.mkdir(parents=True, exist_ok=True)
    progress_path = round_dir / "progress.json"
    repo_path = Path(config.repo_path)
    pools = config.providers
    fallbacks = config.fallback_providers
    all_batches = [*batches, *([integration_batch] if integration_batch else [])]

    progress: dict = {
        "round": round_num,
        "head": head_sha,
        "started_at": time.strftime("%Y-%m-%dT%H:%M:%S%z"),
        "providers": [p.label() for p in pools],
        "fallbacks": [p.label() for p in fallbacks],
        "batches": {
            b.batch_id: {
                "status": "queued",
                "primary": pools[b.primary_provider_idx % len(pools)].label(),
                "stories": [s.key for s in b.stories],
            }
            for b in all_batches
        },
    }
    _write_json_atomic(progress_path, progress)

    def _run_one(batch: ReviewBatch) -> tuple[dict, ParsedBatchReport]:
        out_md = round_dir / f"{batch.batch_id}.md"
        out_err = round_dir / f"{batch.batch_id}.err"
        is_integration = batch.batch_id == INTEGRATION_BATCH_ID
        parse_report = parse_integration_report if is_integration else parse_batch_review_report
        # A report is valid only for the same files. An integration report also needs the same base.
        reviewed = tree_key or head_sha
        cache_key = f"{integration_base}..{reviewed}" if is_integration else reviewed

        out_unchecked = round_dir / f"{batch.batch_id}.unchecked.md"
        # Left by a process that died before the tree check: it proves nothing.
        if out_unchecked.exists():
            out_unchecked.replace(round_dir / f"{batch.batch_id}.interrupted.md")

        # Resumable cache: only for the exact same HEAD and a report that approves every
        # story. A rejected batch is reviewed again, or its verdict could never change.
        if out_md.exists():
            cached = out_md.read_text(encoding="utf-8", errors="replace")
            head_ok, c_prov, c_model = _cached_header_matches(cached, cache_key)
            if head_ok:
                parsed = parse_report(
                    cached, batch, provider=c_prov, model=c_model, round_num=round_num
                )
                if parsed.is_clean:
                    return (
                        {
                            "batch": batch.batch_id,
                            "status": "skipped_existing",
                            "provider": c_prov,
                            "model": c_model,
                            "duration_s": 0.0,
                            "bytes": len(cached),
                        },
                        parsed,
                    )

        batch_keys = {s.key for s in batch.stories}
        if is_integration:
            prompt = build_integration_review_prompt(
                batch,
                repo_path=str(repo_path),
                base_sha=integration_base,
                head_sha=head_sha,
                communication_language=config.communication_language,
                round_num=round_num,
                prior_findings=[f for f in prior_findings if f.batch_id == INTEGRATION_BATCH_ID],
                held_back=integration_held_back,
                suite_status_note=suite_status_note,
                extra_rules=config.extra_rules,
            )
        else:
            prompt = build_batch_review_prompt(
                batch,
                repo_path=str(repo_path),
                head_sha=head_sha,
                communication_language=config.communication_language,
                round_num=round_num,
                prior_findings=[
                    f for f in prior_findings if batch_keys & {f.story_key, *f.involved_keys}
                ],
                fix_commit_range=fix_commit_range,
                suite_status_note=suite_status_note,
                extra_rules=config.extra_rules,
            )
        (round_dir / f"{batch.batch_id}.prompt.txt").write_text(prompt, encoding="utf-8")

        attempt_specs = _provider_attempt_order(batch, pools, fallbacks)
        t0 = time.monotonic()
        err_logs: list[str] = []
        last_rc = -1
        last_parsed: ParsedBatchReport | None = None
        invalid_reason = ""  # why the last provider's answer was rejected

        for attempt, spec in enumerate(attempt_specs, 1):
            invalid_reason = ""
            try:
                if review_runner is not None:
                    rc, stdout, stderr = review_runner(
                        spec, prompt, repo_path, batch.batch_id, attempt
                    )
                else:
                    rc, stdout, stderr = default_review_runner(
                        spec, prompt, repo_path, batch.batch_id, attempt, round_dir=round_dir
                    )
                last_rc = rc
                err_logs.append(f"[provider={spec.label()} attempt={attempt} rc={rc}]\n{stderr}")
                parsed = parse_report(
                    stdout,
                    batch,
                    provider=spec.executable,
                    model=spec.model,
                    round_num=round_num,
                )
                last_parsed = parsed
                if rc == 0 and parsed.is_valid:
                    header = (
                        f"<!-- reviewed_by={spec.executable} model={spec.model} "
                        f"head={cache_key} round={round_num} -->\n"
                    )
                    out_unchecked.write_text(header + stdout + "\n", encoding="utf-8")
                    out_err.write_text("\n".join(err_logs), encoding="utf-8")
                    return (
                        {
                            "batch": batch.batch_id,
                            "status": "ok",
                            "provider": spec.executable,
                            "model": spec.model,
                            "attempt": attempt,
                            "duration_s": round(time.monotonic() - t0, 1),
                            "bytes": len(stdout),
                            "warnings": list(parsed.warnings),
                        },
                        parsed,
                    )
                if rc == 0:
                    invalid_reason = "; ".join(parsed.warnings)
                if stdout:
                    prov_tag = re.sub(r"[^A-Za-z0-9._-]+", "-", spec.executable)
                    (round_dir / f"{batch.batch_id}.{prov_tag}.attempt{attempt}.out").write_text(
                        stdout + "\n", encoding="utf-8"
                    )
                err_logs.append(
                    f"[parse_check table_found={parsed.table_found} missing={list(parsed.missing_keys)} "
                    f"unread={list(parsed.unread_findings)} "
                    f"warnings={list(parsed.warnings)}]"
                )
            except subprocess.TimeoutExpired as exc:
                last_rc = 124
                err_logs.append(
                    f"[provider={spec.label()} attempt={attempt} TIMEOUT {_timeout_detail(exc)}]"
                )
            except Exception as exc:  # noqa: BLE001 - provider errors trigger fallback
                last_rc = -1
                err_logs.append(
                    f"[provider={spec.label()} attempt={attempt} EXCEPTION {type(exc).__name__}: {exc}]"
                )
            if attempt < len(attempt_specs) and retry_delay_seconds > 0:
                time.sleep(retry_delay_seconds)

        out_err.write_text("\n".join(err_logs), encoding="utf-8")
        # Fail-closed verdicts for every story in a failed batch.
        if last_parsed is not None and last_parsed.table_found:
            # Keep parsed findings/verdicts for any non-approved stories, but ensure missing stay MISSING.
            failed_verdicts: dict[str, StoryVerdict] = {}
            for s in batch.stories:
                prev = last_parsed.verdicts.get(s.key)
                if prev and prev.verdict in ("CHANGES_REQUESTED", "BLOCKED", "MISSING"):
                    failed_verdicts[s.key] = prev
                else:
                    failed_verdicts[s.key] = StoryVerdict(
                        key=s.key,
                        short_id=s.short_id,
                        verdict="ERROR",
                        critical=0,
                        high=0,
                        medium=0,
                        summary=f"Lote {batch.batch_id} incompleto/falhou em todos os providers (rc={last_rc})",
                        batch_id=batch.batch_id,
                        provider="",
                        model="",
                        round_num=round_num,
                    )
            fail_parsed = ParsedBatchReport(
                table_found=False,
                verdicts=failed_verdicts,
                findings=last_parsed.findings,
                missing_keys=last_parsed.missing_keys,
                warnings=last_parsed.warnings,
                unread_findings=last_parsed.unread_findings,
            )
        else:
            fail_parsed = ParsedBatchReport(
                table_found=False,
                verdicts={
                    s.key: StoryVerdict(
                        key=s.key,
                        short_id=s.short_id,
                        verdict="ERROR",
                        critical=0,
                        high=0,
                        medium=0,
                        summary=f"Lote {batch.batch_id} falhou em todos os providers (rc={last_rc})",
                        batch_id=batch.batch_id,
                        provider="",
                        model="",
                        round_num=round_num,
                    )
                    for s in batch.stories
                },
                findings=(),
                missing_keys=tuple(s.key for s in batch.stories),
            )
        return (
            {
                "batch": batch.batch_id,
                "status": "failed",
                "rc": last_rc,
                "reason": invalid_reason,
                "duration_s": round(time.monotonic() - t0, 1),
            },
            fail_parsed,
        )

    # Create one ThreadPoolExecutor per primary provider pool so each provider
    # respects its own concurrency cap independently.
    executors = [
        concurrent.futures.ThreadPoolExecutor(max_workers=max(1, p.workers))
        for p in pools
    ]
    batch_results: dict[str, dict] = {}
    verdicts_out: dict[str, StoryVerdict] = {}
    findings_out: list[ReviewFinding] = []
    integration_report: ParsedBatchReport | None = None
    futs: dict[concurrent.futures.Future, ReviewBatch] = {}
    try:
        for batch in all_batches:
            pool_idx = batch.primary_provider_idx % len(executors)
            progress["batches"][batch.batch_id]["status"] = "running"
            futs[executors[pool_idx].submit(_run_one, batch)] = batch
        _write_json_atomic(progress_path, progress)

        for fut in concurrent.futures.as_completed(futs):
            batch = futs[fut]
            res, parsed = fut.result()
            batch_results[batch.batch_id] = res
            progress["batches"][batch.batch_id].update(res)
            _write_json_atomic(progress_path, progress)
            if batch is integration_batch:
                integration_report = parsed if res["status"] != "failed" else None
            else:
                verdicts_out.update(parsed.verdicts)
                findings_out.extend(parsed.findings)
            done = len(batch_results)
            print(
                f"batch_review R{round_num} [{done}/{len(all_batches)}] {batch.batch_id} "
                f"({res.get('provider') or 'none'}): {res['status']} in {res.get('duration_s')}s",
                flush=True,
            )
    finally:
        for ex in executors:
            ex.shutdown(wait=True)

    progress["finished_at"] = time.strftime("%Y-%m-%dT%H:%M:%S%z")
    _write_json_atomic(progress_path, progress)
    return batch_results, verdicts_out, findings_out, integration_report


# ---------------------------------------------------------------------------
# Suite check & sprint-status promotion
# ---------------------------------------------------------------------------


def run_test_suite(
    repo: str | Path,
    test_command: str,
    timeout: int = 1800,
) -> tuple[bool, str, str]:
    """Run ``test_command`` and verify HEAD did not drift mid-run."""
    if not test_command.strip():
        return True, _git_out(repo, "rev-parse", "HEAD"), ""
    before_head = _git_out(repo, "rev-parse", "HEAD")
    try:
        proc = subprocess.run(
            test_command,
            shell=True,
            cwd=str(repo),
            capture_output=True,
            text=True,
            timeout=timeout,
        )
    except Exception as exc:  # noqa: BLE001
        return False, before_head, f"suite exception: {type(exc).__name__}: {exc}"
    after_head = _git_out(repo, "rev-parse", "HEAD")
    output = ((proc.stdout or "") + "\n" + (proc.stderr or "")).strip()
    if proc.returncode != 0:
        if not output:
            output = f"command `{test_command}` exited with code {proc.returncode} (no stdout/stderr)"
        return False, after_head, output
    if before_head != after_head:
        return False, after_head, f"HEAD drifted during test suite ({before_head[:8]} -> {after_head[:8]})"
    return True, after_head, output


def promote_approved_stories(
    repo: str | Path,
    sprint_status_rel: str,
    approved_keys: Sequence[str],
    *,
    epic_key: str = "batch-review",
) -> tuple[list[str], str]:
    """Promote verified ``APPROVED`` stories to ``done`` in ``sprint-status.yaml``."""
    keys = list(dict.fromkeys(approved_keys))
    if not keys:
        return [], ""
    repo_path = Path(repo)
    ss_full = repo_path / sprint_status_rel
    if not ss_full.is_file():
        return [], f"{sprint_status_rel} not found"
    original = ss_full.read_text(encoding="utf-8")
    lines = original.splitlines(keepends=True)
    today = date.today().isoformat()
    new_lines, marked = mark_stories_done(lines, keys, today, "done")
    if not marked:
        return [], "no matching keys in sprint-status.yaml"
    new_text = "".join(new_lines)
    if new_text == original:
        return marked, ""
    ss_full.write_text(new_text, encoding="utf-8")
    try:
        yaml.safe_load(new_text)
    except Exception as exc:  # noqa: BLE001
        ss_full.write_text(original, encoding="utf-8")
        return [], f"sprint-status became invalid YAML ({exc}); reverted"

    add = _git(repo_path, "add", sprint_status_rel)
    if add.returncode != 0:
        _git(repo_path, "restore", "--staged", "--worktree", sprint_status_rel)
        return [], add.stderr.strip()
    msg = f"chore(sprint): {epic_key} batch-review -> done ({len(marked)} stories)"
    commit = _git(repo_path, "commit", "--only", sprint_status_rel, "-m", msg)
    if commit.returncode != 0 and "nothing to commit" not in (commit.stdout + commit.stderr).lower():
        _git(repo_path, "restore", "--staged", "--worktree", sprint_status_rel)
        return [], (commit.stderr or commit.stdout).strip()
    return marked, ""


# ---------------------------------------------------------------------------
# Rerun: output directory, run metadata and printed command
# ---------------------------------------------------------------------------


def _review_output_root(repo: str | Path) -> Path:
    """Return the review directory in the git common dir, where the merge lock lives."""
    common = _git_out(repo, "rev-parse", "--git-common-dir")
    if not common:
        raise ValueError(f"not a git repository: {repo}")
    return (Path(repo) / common).resolve() / "tea-epic-waves" / "batch-review"


def default_review_output_dir(repo: str | Path, epic_key: str, base_head: str) -> Path:
    """Return the review directory of one run, without creating it.

    It survives a reboot, never shows in ``git status``, and no run deletes it.
    """
    if not base_head:
        raise ValueError("the default review output directory needs the base of the run")
    return (
        _review_output_root(repo)
        / _safe_ref_component(str(epic_key))
        / _safe_ref_component(base_head[:12])
    )


def _pass_is_pending(metadata: Mapping[str, Any]) -> bool:
    return bool(metadata["integration_pending"] or metadata["integration_open"])


def integration_pass_is_due(
    repo: str | Path,
    metadata: Mapping[str, Any],
    sprint_status_path: str,
    story_keys: Sequence[str],
) -> bool:
    """Tell whether a review of ``story_keys`` in a recorded run needs the integration pass.

    It does when the last pass is pending, when a story was not in the last valid
    pass, or when code changed after the HEAD that this pass reviewed. The
    sprint-status file does not count: the promotion commits it. A run of one
    story does not need the pass. Without a valid pass, only a story outside the
    recorded run makes it due. Pass the metadata as recorded, before any join
    with ``story_keys``.
    """
    requested = set(story_keys)
    if len(requested | set(metadata["story_keys"])) < 2:
        return False
    if _pass_is_pending(metadata):
        return True
    reviewed = metadata["integration_head"]
    if requested - set(metadata["integration_covered" if reviewed else "story_keys"]):
        return True
    if not reviewed:
        return False
    if not is_ancestor(repo, reviewed):
        return True
    # Bytes: a file name can have any encoding.
    diff = subprocess.run(
        ["git", "diff", "--no-renames", "--name-only", "-z", reviewed, "HEAD"],
        cwd=str(repo),
        capture_output=True,
        check=False,
    )
    changed = {f for f in diff.stdout.split(b"\0") if f}
    return diff.returncode != 0 or bool(
        changed - {os.fsencode(os.path.normpath(sprint_status_path))}
    )


def load_run_metadata(path: Path) -> dict | None:
    """Read the metadata of a review run, or ``None`` when the file does not exist.

    Raises ``ValueError`` when the file is unreadable or malformed: to treat it
    as absent would drop an open integration verdict.
    """
    try:
        meta = json.loads(path.read_text(encoding="utf-8"))
    except FileNotFoundError:
        return None
    except (OSError, ValueError) as exc:
        raise ValueError(f"corrupt review metadata {path}: {exc}. {DELETE_RECORD_ACTION}") from exc
    valid = (
        isinstance(meta, dict)
        and isinstance(meta.get("base_head"), str)
        and isinstance(meta.get("integration_base"), str)
        and isinstance(meta.get("story_keys"), list)
        and all(isinstance(k, str) for k in meta["story_keys"])
        and isinstance(meta.get("integration_open"), list)
        and all(isinstance(f, dict) for f in meta["integration_open"])
        and isinstance(meta.get("integration_pending"), bool)
        and isinstance(meta.get("integration_head"), str)
        and isinstance(meta.get("integration_covered"), list)
        and all(isinstance(k, str) for k in meta["integration_covered"])
    )
    if not valid:
        raise ValueError(
            f"corrupt review metadata {path}: missing key or wrong type. {DELETE_RECORD_ACTION}"
        )
    return meta


def _select_run_dir(out_dir: Path, base_head: str) -> tuple[Path, dict | None]:
    """Return the effective directory of a run and the metadata that it continues.

    A pending run of another base keeps its directory, and this run gets its own
    subdirectory. A settled one is replaced.
    """
    path = out_dir / RUN_METADATA_NAME
    previous = load_run_metadata(path)
    if not previous or not base_head or previous["base_head"] in ("", base_head):
        return out_dir, previous
    run_dir = out_dir / _safe_ref_component(base_head[:12])
    recorded = load_run_metadata(run_dir / RUN_METADATA_NAME)
    if recorded:
        return run_dir, recorded
    owner = f"batch_review: WARNING: {path} belongs to a run with another base ({previous['base_head']})"
    if not _pass_is_pending(previous):
        print(f"{owner}; replacing it", file=sys.stderr, flush=True)
        return out_dir, None
    print(
        f"{owner} whose integration pass is still pending; this run writes to {run_dir}",
        file=sys.stderr,
        flush=True,
    )
    return run_dir, None


def _pending_runs(
    repo: Path, output_dir: Path | None, own_path: Path | None, story_keys: Sequence[str]
) -> list[tuple[Path, dict]]:
    """Return ``(directory, metadata)`` of the other pending runs that share a story.

    Searches the default root and an explicit output directory with its direct
    subdirectories. A subdirectory of a run also searches that run. Raises
    ``ValueError`` when a record is corrupt.
    """
    paths = set(_review_output_root(repo).glob(f"*/*/{RUN_METADATA_NAME}"))
    if output_dir:
        roots = [output_dir]
        if (output_dir.parent / RUN_METADATA_NAME).is_file():
            roots.append(output_dir.parent)
        for root in roots:
            paths.update(root.glob(RUN_METADATA_NAME), root.glob(f"*/{RUN_METADATA_NAME}"))
    others = {path.resolve() for path in paths} - {own_path.resolve() if own_path else None}
    runs = [(path.parent, load_run_metadata(path)) for path in sorted(others)]
    return [
        (run_dir, meta)
        for run_dir, meta in runs
        if meta and _pass_is_pending(meta) and set(story_keys) & set(meta["story_keys"])
    ]


def _resolve_integration_base(repo: Path, bases: Sequence[tuple[str, str]]) -> tuple[str, str]:
    """Return ``(full sha, reason)`` of the oldest base; the pass can start only without a reason.

    ``bases`` has ``(source, commit)`` of this run and of the runs that it inherits:
    the base of this run alone would hide their merges. The reason names only the
    sources to correct.
    """
    named, shas = [], []
    for source, base in bases:
        sha = branch_tip(repo, base) if base else ""
        if not base:
            named.append(f"{source}: there is no base commit")
        elif not sha:
            named.append(f"{source}: {base} is not a commit of this repository")
        elif not is_ancestor(repo, sha):
            named.append(f"{source}: {base} is not an ancestor of HEAD")
        else:
            shas.append((source, sha))
    problem, oldest = "unusable base", ""
    if not named:
        unrelated = {
            item
            for pair in combinations(shas, 2)
            if not (is_ancestor(repo, pair[0][1], pair[1][1]) or is_ancestor(repo, pair[1][1], pair[0][1]))
            for item in pair
        }
        named = [f"{source}: {sha}" for source, sha in shas if (source, sha) in unrelated]
        problem = "these bases are valid but unrelated to each other"
    if not named:
        oldest = next(b for _, b in shas if all(is_ancestor(repo, b, other) for _, other in shas))
        if oldest == _git_out(repo, "rev-parse", "HEAD"):
            named = [f"{source}: there are no commits after {sha}" for source, sha in shas]
            problem = "nothing to review"
    if not named:
        return oldest, ""
    return oldest, f"integration pass not run: {problem}: {'; '.join(named)}. {DELETE_RECORD_ACTION}"


def _open_finding(raw: Mapping[str, Any]) -> ReviewFinding:
    """Rebuild a recorded integration finding, only to show it to the next reviewer."""
    text = {
        name: str(raw.get(name) or "")
        for name in ("severity", "story_key", "story_short_id", "title", "location", "body")
    }
    return ReviewFinding(**text, batch_id=INTEGRATION_BATCH_ID, round_num=0)


_SECRET_NAME = (
    r"[\w-]*(?:passw(?:or)?d|passphrase|[_-]pass|secret|token(?!s)|credential"
    r"|(?:api|access|private)[_-]?key)[\w-]*"
)
# A value that starts with ``$`` is a reference to a variable, not a secret.
_SECRET_VALUE = r"""(?!["']?\$)(?:"[^"]*"|'[^']*'|[^\s;&|"'])+"""
_HEADER_VALUE = r"""(?!\$)[^\s"']+"""
_SECRET_RES = (
    re.compile(rf"({_SECRET_NAME}=|--{_SECRET_NAME}\s+){_SECRET_VALUE}", re.I),
    re.compile(rf"(\b(?:[A-Z0-9]+_)+(?:KEY|PWD|PASS)=|\bPASS=){_SECRET_VALUE}"),
    re.compile(
        rf"(\bauthorization:\s*(?:\w+\s+)?|\bx-{_SECRET_NAME}:\s*)(?!\w+\s+\$){_HEADER_VALUE}", re.I
    ),
    re.compile(r"""(\bcookie:\s*)(?!\$)[^"'\n]+""", re.I),
    re.compile(r"""(\bcurl\b[^|;&\n]*?\s(?:-u|--user)[\s=]*["']?[^\s:"'$]+:)(?!\$)[^\s"']+"""),
    re.compile(r"(://[^\s:/@]*:)(?!\$)[^\s@]+(?=@)"),
    re.compile(r"(https?://)(?![\$\[])[^\s:/@]{8,}(?=@)"),
    re.compile(r"()\b(?:sk-|gh[opsur]_|glpat-|github_pat_|xox[abp]-|AKIA)[\w-]{16,}"),
)


def _redact_secrets(text: str) -> str:
    """Replace the values that look like secrets. This is a heuristic."""
    for pattern in _SECRET_RES:
        text = pattern.sub(lambda m: m.group(1) + REDACTED, text)
    return text


def render_rerun_command(
    config: BatchReviewConfig, output_dir: Path, pending: Sequence[str]
) -> str:
    """Return the shell command that repeats this review over ``pending``."""

    def providers_json(specs: Sequence[ProviderSpec]) -> str:
        rows = [{**asdict(p), "command": _redact_secrets(p.command)} for p in specs]
        return json.dumps(rows, ensure_ascii=False) if rows else ""

    options = {
        "--repo": str(Path(config.repo_path).resolve()),
        "--stories": ",".join(pending),
        "--base-head": config.run_base_head,
        "--output-dir": str(output_dir),
        "--sprint-status": config.sprint_status_path,
        "--impl-dir": config.implementation_artifacts_dir,
        "--target": config.target_branch,
        "--providers": providers_json(config.providers),
        "--fallback-providers": providers_json(config.fallback_providers),
        "--fix-harness": config.fix_harness,
        "--fix-harness-command": _redact_secrets(config.fix_command),
        "--fix-model": config.fix_model,
        "--fix-timeout": str(config.fix_timeout),
        "--max-stories": str(config.max_stories_per_batch),
        "--max-parallel": str(config.max_parallel),
        "--max-rounds": str(config.max_rounds),
        "--test-command": _redact_secrets(config.test_command),
        "--test-timeout": str(config.test_timeout),
        "--lang": config.communication_language,
        "--extra-rules": _redact_secrets(config.extra_rules),
    }
    flags = {
        "--no-auto-fix": not config.auto_fix,
        "--no-promote": not config.promote_approved,
        "--defer-tests": config.defer_tests,
        # Without a base, the CLI turns the pass off by itself and warns.
        "--no-integration-pass": not config.integration_pass and bool(config.run_base_head),
    }
    argv = [sys.executable or "python3", "-m", "the_edge_agent.bmad_epic_waves_batch_review"]
    for name, value in options.items():
        if value.startswith("-"):
            argv.append(f"{name}={value}")  # argparse would read it as an option
        elif value:
            argv.extend([name, value])
    argv.extend(name for name, on in flags.items() if on)
    return shlex.join(argv)


# ---------------------------------------------------------------------------
# Consolidated report generation
# ---------------------------------------------------------------------------


def render_consolidated_report(summary: dict) -> str:
    """Render a concise human-readable Markdown report of the batch review run."""
    lines = [
        "# BMAD Epic Waves — Relatório de Batch Code Review",
        "",
        f"- **HEAD final:** `{summary.get('final_head', '')[:12]}`",
        f"- **Stories avaliadas:** {summary.get('total_stories', 0)}",
        f"- **APPROVED:** {len(summary.get('approved', []))}",
        f"- **CHANGES_REQUESTED:** {len(summary.get('changes_requested', []))}",
        f"- **BLOCKED:** {len(summary.get('blocked', []))}",
        f"- **ERROR/MISSING:** {len(summary.get('errored', []))}",
        f"- **Rodadas executadas:** {len(summary.get('rounds', []))}",
        f"- **Commits de correção:** {', '.join(f'`{c[:10]}`' for c in summary.get('fix_commits', [])) or 'nenhum'}",
        f"- **Suíte de testes:** {summary.get('suite_status', 'não executada')}",
        f"- **Promovidas para `done`:** {len(summary.get('promoted_done', []))}",
        "",
    ]
    if summary.get("halt_reason"):
        lines.extend([f"> **Atenção (fail-closed):** {summary['halt_reason']}", ""])
    if summary.get("dirty_at_start"):
        paths = ", ".join(f"`{p}`" for p in summary["dirty_at_start"])
        lines.extend([f"> **Arquivos não commitados no início deste review:** {paths}", ""])

    lines.extend([
        "## Veredito Final por Story",
        "",
        "| Story | Veredito | Critical | High | Medium | Rodada | Provider | Resumo |",
        "| :--- | :--- | :-: | :-: | :-: | :-: | :--- | :--- |",
    ])
    for v in summary.get("verdicts", {}).values():
        lines.append(
            f"| `{v['short_id']}` | **{v['verdict']}** | {v['critical']} | {v['high']} | {v['medium']} "
            f"| R{v['round_num']} | `{v['provider']}:{v['model']}` | {v['summary']} |"
        )

    # A failed answer can hold findings that no list below has.
    failed = [
        (entry["round"], batch_id, result)
        for entry in summary.get("rounds", [])
        for batch_id, result in entry["batches"].items()
        if result["status"] == "failed"
    ]
    if failed:
        lines.extend(["", "## Lotes sem Resposta Válida", ""])
        lines.extend(
            f"- **`{batch_id}`, rodada {number}:** {result['reason'] or 'nenhum provider deu uma resposta válida'}. "
            f"As respostas recebidas, se houver, estão em `round-{number}/{batch_id}.*.out`."
            for number, batch_id, result in failed
        )

    def add_findings(items: Sequence[Mapping[str, Any]]) -> None:
        for f in items:
            lines.append(
                f"### [{f['severity']}] [{f['story_short_id']}] {f['title']} — `{f['location']}`"
            )
            if f.get("body"):
                lines.append(f["body"])
            lines.append("")

    open_findings = summary.get("open_findings", [])
    non_blocking = summary.get("non_blocking_findings", [])
    lines.extend(["", "## Achados em Aberto", ""])
    if not open_findings and summary.get("integration_findings"):
        lines.append("Nenhum achado dos lotes em aberto. Veja os achados do passe de integração abaixo.")
    elif not open_findings and non_blocking:
        lines.append("Nenhum achado bloqueia uma story. Veja abaixo os achados das stories aprovadas.")
    elif not open_findings:
        lines.append("Nenhum achado CRITICAL, HIGH ou MEDIUM em aberto.")
    else:
        add_findings(open_findings)
    if non_blocking:
        lines.extend([
            "",
            "## Achados que Não Bloquearam",
            "",
            "O revisor aprovou estas stories com os achados abaixo. Ninguém os corrigiu.",
            "",
        ])
        add_findings(non_blocking)

    integration = summary.get("integration")
    if integration:
        if not integration["ok"]:
            result = "**falhou**, nenhuma story foi promovida"
        else:
            result = "executado" if integration["ran"] else "não executado"
        lines.extend(["", "## Passe de Integração", "", f"- **Resultado:** {result}"])
        if integration["reason"]:
            lines.append(f"- **Motivo:** {integration['reason']}")
        if summary.get("integration_inherited"):
            lines.append(
                f"- **Execuções herdadas:** {', '.join(f'`{d}`' for d in summary['integration_inherited'])}; "
                f"o passe começa no commit `{summary['integration_base'][:12]}`"
            )
        integration_findings = summary.get("integration_findings", [])
        lines.extend([f"- **Achados em aberto:** {len(integration_findings)}", ""])
        for f in integration_findings:
            lines.append(f"### [{f['severity']}] {f['title']} (`{f['location'] or 'sem local'}`)")
            lines.append(f"- **Stories reabertas:** {', '.join(f'`{k}`' for k in f['involved_keys'])}")
            if f.get("body"):
                lines.append(f["body"])
            lines.append("")

    rerun_command = summary.get("rerun_command")
    if rerun_command:
        lines.extend([
            "",
            "## Repetir o Review",
            "",
            "Este comando revisa só as stories pendentes, com as opções desta execução:",
            "",
            "```bash",
            rerun_command,
            "```",
        ])
        if REDACTED in rerun_command:
            lines.extend([
                "",
                f"Um valor com aparência de segredo foi trocado por `{REDACTED}`. "
                "Preencha o valor antes de executar.",
            ])

    return "\n".join(lines).rstrip() + "\n"


# ---------------------------------------------------------------------------
# End-to-end orchestrator
# ---------------------------------------------------------------------------


def _outside_integration_keys(
    verdicts: Mapping[str, StoryVerdict],
    findings: Sequence[ReviewFinding],
    story_keys: Sequence[str],
) -> list[str]:
    """List the stories outside this review that the pass rejected on their own.

    A finding that also names a story of this review already holds that story
    back, so it is not listed.
    """
    inside = set(story_keys)
    shared = {k for f in findings if inside & set(f.involved_keys) for k in f.involved_keys}
    alone = {k for f in findings if not inside & set(f.involved_keys) for k in f.involved_keys}
    rejected = {k for k, v in verdicts.items() if v.verdict != "APPROVED"}
    return sorted(alone | (rejected - inside - shared), key=_natural_key)


def execute_batch_review(
    config: BatchReviewConfig,
    *,
    epic_key: str = "batch-review",
    review_runner: ReviewRunner | None = None,
    fix_runner: FixRunner | None = None,
    retry_delay_seconds: float = 2.0,
) -> dict:
    """Run the full deferred batch-review (+ optional fix/re-verify) pipeline."""
    repo_path = Path(config.repo_path).resolve()
    if not config.story_keys:
        return {
            "ran": False,
            "all_approved": True,
            "total_stories": 0,
            "approved": [],
            "changes_requested": [],
            "blocked": [],
            "errored": [],
            "pending_review": [],
            "promoted_done": [],
            "fix_commits": [],
            "rounds": [],
            "verdicts": {},
            "open_findings": [],
            "non_blocking_findings": [],
            "integration": {"ran": False, "ok": True, "reason": "no stories to review"},
            "integration_findings": [],
            "report_path": "",
            "summary_path": "",
            "suite_green": None,
            "verified_head": "",
            "halt_reason": "",
            "dirty_at_start": [],
            "rerun_command": "",
        }

    if not config.providers:
        pools, fallbacks = resolve_review_providers(
            max_parallel=config.max_parallel,
        )
        config.providers = pools
        config.fallback_providers = fallbacks

    # Full SHA: a symbolic base would move with the next commit.
    base_head = config.run_base_head and (
        branch_tip(repo_path, config.run_base_head) or config.run_base_head
    )
    if config.output_dir:
        out_dir = Path(config.output_dir)
        if not out_dir.is_absolute():
            out_dir = (repo_path / out_dir).resolve()
    elif base_head:
        out_dir = default_review_output_dir(repo_path, epic_key, base_head)
    else:
        safe_epic = re.sub(r"[^A-Za-z0-9._-]+", "-", str(epic_key or "batch-review"))
        out_dir = Path(tempfile.gettempdir()) / "tea-epic-waves" / f"batch-review-{safe_epic}"

    # If the user explicitly placed output_dir inside repo_path, exclude it
    # from working-tree mutation checks so writing reports does not trip fail-closed.
    ignore_prefixes: tuple[str, ...] = ()
    try:
        rel_out = out_dir.resolve().relative_to(repo_path)
        ignore_prefixes = (rel_out.as_posix(),)
    except ValueError:
        ignore_prefixes = ()

    # The temporary directory is shared by unrelated runs, so it has no previous run.
    explicit_dir = out_dir if config.output_dir else None
    previous = None
    inherited: list[tuple[Path, dict]] = []
    record_error = ""
    own_record_ok = False
    try:
        if config.output_dir or base_head:
            out_dir, previous = _select_run_dir(out_dir, base_head)
        own_record_ok = True
        inherited = _pending_runs(
            repo_path, explicit_dir, out_dir / RUN_METADATA_NAME, config.story_keys
        )
    except ValueError as exc:
        record_error = str(exc)
    out_dir.mkdir(parents=True, exist_ok=True)
    metadata_path = out_dir / RUN_METADATA_NAME
    if inherited and not config.integration_pass:
        print(
            "batch_review: WARNING: the integration pass is off, and these runs with the same "
            "stories still need it: " + ", ".join(str(run_dir) for run_dir, _ in inherited),
            file=sys.stderr,
            flush=True,
        )

    stories = discover_story_review_inputs(
        repo_path,
        config.story_keys,
        implementation_artifacts_dir=config.implementation_artifacts_dir,
        run_base_head=config.run_base_head,
        merged_tips=config.merged_tips,
    )
    stories_by_key = {s.key: s for s in stories}

    rounds_log: list[dict] = []
    batch_verdicts: dict[str, StoryVerdict] = {}
    # Always batch_verdicts combined with integration_verdicts. Every decision
    # about a story (approved, to fix, next round, promotion) reads this one.
    final_verdicts: dict[str, StoryVerdict] = {}
    # Last valid report of the integration pass, replaced as a whole.
    integration_verdicts: dict[str, StoryVerdict] = {}
    integration_findings: list[ReviewFinding] = []
    integration = {"ran": False, "ok": True, "reason": "integration pass is disabled"}
    integration_stories: list[StoryReviewInput] = []
    integration_base = ""
    findings_by_story: dict[str, list[ReviewFinding]] = {}
    fix_commits: list[str] = []
    # An unreadable record can hide an open integration verdict: review nothing.
    halt_reason = record_error
    if record_error:
        print(f"batch_review: FAIL-CLOSED: {halt_reason}", file=sys.stderr, flush=True)
    suite_green: bool | None = None
    verified_head = ""
    suite_failure_output = ""
    suite_status_note = ""

    recorded_runs = [*([previous] if previous else []), *(meta for _, meta in inherited)]
    pass_base = (previous["integration_base"] if previous else "") or base_head
    pass_bases = [(str(run_dir / RUN_METADATA_NAME), meta["integration_base"]) for run_dir, meta in inherited]
    if pass_base or not inherited:
        own_source = str(metadata_path)
        if not previous or not previous["integration_base"]:
            # An empty base in the record accepts any --base-head. A bad one refuses the correct one.
            action = f"correct the option and delete {metadata_path}, which records it"
            own_source = f"--base-head of this run ({action if pass_base else 'pass the option'})"
        pass_bases.insert(0, (own_source, pass_base))
    oldest_base, base_error = _resolve_integration_base(repo_path, pass_bases)
    if inherited:
        pass_base = oldest_base or pass_base
        if config.integration_pass and not base_error:
            print(
                "batch_review: this run inherits the pending integration pass of "
                f"{', '.join(str(run_dir) for run_dir, _ in inherited)}; "
                f"the pass starts from {pass_base[:12]}",
                file=sys.stderr,
                flush=True,
            )
    open_before: list[dict] = []
    for finding in (f for meta in recorded_runs for f in meta["integration_open"]):
        if finding not in open_before:
            open_before.append(finding)
    metadata = {
        "base_head": base_head or (previous["base_head"] if previous else ""),
        # Base of the pass: older than base_head when this run inherits another one.
        "integration_base": pass_base,
        "story_keys": list(
            dict.fromkeys(
                [
                    *(k for meta in recorded_runs for k in meta["story_keys"]),
                    *config.integration_story_keys,
                    *config.story_keys,
                ]
            )
        ),
        "integration_open": open_before,
        "integration_pending": bool(record_error or inherited)
        or bool(previous and _pass_is_pending(previous)),
        # HEAD and stories of the last valid pass.
        "integration_head": previous["integration_head"] if previous else "",
        "integration_covered": previous["integration_covered"] if previous else [],
    }
    round_one_batches = plan_review_batches(
        stories,
        max_stories=config.max_stories_per_batch,
        num_providers=len(config.providers),
    )
    # Holds for every round. Otherwise each round asks integration_pass_is_due.
    integration_forced = config.integration_pass and (
        len(round_one_batches) > 1 or config.integration_force or bool(inherited)
    )
    if config.integration_pass:
        integration["reason"] = "a single batch already reviewed every story"

    # Written before any review: if this process dies, a rerun still knows that
    # the pass was due. The end of the run settles it.
    metadata["integration_pending"] = (
        metadata["integration_pending"]
        or integration_forced
        or bool(
            previous
            and integration_pass_is_due(
                repo_path, previous, config.sprint_status_path, config.story_keys
            )
        )
    )
    if own_record_ok:
        _write_json_atomic(metadata_path, metadata)

    def pass_is_due() -> bool:
        return config.integration_pass and (
            integration_forced
            or integration_pass_is_due(
                repo_path, metadata, config.sprint_status_path, config.story_keys
            )
        )

    # No review can correct the base of a record.
    if recorded_runs and base_error and not halt_reason and pass_is_due():
        integration.update(ok=False, reason=base_error)
        halt_reason = base_error
        print(f"batch_review: FAIL-CLOSED: {halt_reason}", file=sys.stderr, flush=True)

    # An edit that is already here is not a mutation, but every reviewer reads it.
    start_snap = snapshot_git_tree(repo_path, ignore_prefixes=ignore_prefixes)
    dirty_at_start = _dirty_paths(start_snap)
    if dirty_at_start:
        print(f"batch_review: uncommitted files at the start: {', '.join(dirty_at_start)}", flush=True)
    edited_at_start = _edited_paths(start_snap)
    if edited_at_start and config.promote_approved and not halt_reason:
        # An approval would be about code that HEAD does not have.
        halt_reason = (
            "uncommitted edits at the start of the review: " + ", ".join(edited_at_start[:10])
            + ". Discard or commit them, then repeat the review"
        )
        print(f"batch_review: FAIL-CLOSED: {halt_reason}", file=sys.stderr, flush=True)

    # Measure the merged tree upfront, also when each story ran its own suite: no story
    # may become done on a red tree, and the reviewers need the real status.
    if config.test_command and not halt_reason:
        if config.lock_owner:
            heartbeat_main_repo_lock(str(repo_path), config.lock_owner)
        ok, sha, out = run_test_suite(repo_path, config.test_command, timeout=config.test_timeout)
        suite_green = ok
        verified_head = sha if ok else ""
        if ok:
            suite_status_note = f"Full test suite (`{config.test_command}`) PASSED at HEAD `{sha[:12]}`."
        else:
            suite_failure_output = out
            suite_status_note = (
                f"Full test suite (`{config.test_command}`) FAILED at HEAD `{sha[:12]}`:\n"
                f"```\n{out[-1500:]}\n```"
            )
        print(
            f"batch_review: pre-review suite ({config.test_command}) -> {'GREEN' if ok else 'RED'} at {sha[:8]}",
            flush=True,
        )

    pending_story_keys = [s.key for s in stories]
    prior_findings: list[ReviewFinding] = [_open_finding(f) for f in open_before]
    fix_commit_range = ""

    max_rounds = max(1, int(config.max_rounds))
    for round_num in range(1, max_rounds + 1):
        if halt_reason:
            break
        if config.lock_owner:
            heartbeat_main_repo_lock(str(repo_path), config.lock_owner)

        head_sha = _git_out(repo_path, "rev-parse", "HEAD")
        before_snap = snapshot_git_tree(repo_path, ignore_prefixes=ignore_prefixes)

        round_stories = [stories_by_key[k] for k in pending_story_keys if k in stories_by_key]
        batches = plan_review_batches(
            round_stories,
            max_stories=config.max_stories_per_batch,
            num_providers=len(config.providers),
        )
        integration_due = pass_is_due()
        if integration_due and not integration_stories:
            # Resolved once: a symbolic base must not move with the fix commits.
            # Not before this round: a fix commit can come after a base that was HEAD.
            oldest_base, base_error = _resolve_integration_base(repo_path, pass_bases)
            integration_base = "" if base_error else oldest_base[:12]
            integration.update(ok=not base_error, reason=base_error)
            # The whole run, with story_keys: no pending story may skip the pass.
            integration_stories = discover_story_review_inputs(
                repo_path,
                metadata["story_keys"],
                implementation_artifacts_dir=config.implementation_artifacts_dir,
                run_base_head=pass_base,
                merged_tips=config.merged_tips,
            )
        integration_batch = (
            ReviewBatch(
                batch_id=INTEGRATION_BATCH_ID,
                title="Integration pass",
                epic_num="",
                stories=tuple(integration_stories),
                primary_provider_idx=len(batches) % len(config.providers),
            )
            if integration_due and integration_base
            else None
        )
        round_dir = out_dir / f"round-{round_num}"
        batch_results, round_verdicts, round_findings, integration_report = run_review_round(
            batches=batches,
            config=config,
            head_sha=head_sha[:12],
            tree_key=_review_cache_key(before_snap),
            round_num=round_num,
            round_dir=round_dir,
            prior_findings=prior_findings,
            fix_commit_range=fix_commit_range,
            suite_status_note=suite_status_note,
            review_runner=review_runner,
            retry_delay_seconds=retry_delay_seconds,
            integration_batch=integration_batch,
            integration_base=integration_base,
            integration_held_back=[
                v
                for k, v in integration_verdicts.items()
                if v.verdict != "APPROVED"
                and not any(k in f.involved_keys for f in integration_findings)
            ],
        )

        after_snap = snapshot_git_tree(repo_path, ignore_prefixes=ignore_prefixes)
        mutated, mut_reason = tree_mutated(before_snap, after_snap)
        settle_round_reports(round_dir, batch_results, mutated=mutated)

        batch_verdicts.update(round_verdicts)
        if integration_report is not None:
            integration_verdicts = integration_report.verdicts
            integration_findings = list(integration_report.findings)
            integration = {"ran": True, "ok": True, "reason": ""}
            if not mutated:  # a rejected report proves no earlier finding fixed
                metadata["integration_open"] = [asdict(f) for f in integration_findings]
            metadata["integration_pending"] = (
                mutated
                or bool(integration_findings)
                or any(v.verdict != "APPROVED" for v in integration_verdicts.values())
            )
            if not mutated:
                metadata["integration_head"] = head_sha
                metadata["integration_covered"] = [s.key for s in integration_stories]
        elif integration_batch is not None:
            # The previous findings, if any, stay open: nothing proved them fixed.
            metadata["integration_pending"] = True
            failed = batch_results[INTEGRATION_BATCH_ID]
            integration = {
                "ran": True,
                "ok": False,
                "reason": (
                    f"integration pass failed in round {round_num}: no provider returned a valid "
                    f"report (last rc={failed['rc']})"
                    + (f": {failed['reason']}" if failed["reason"] else "")
                ),
            }
        final_verdicts = combine_verdicts(batch_verdicts, integration_verdicts)
        round_final = {k: final_verdicts[k] for k in round_verdicts}
        for s in round_stories:
            findings_by_story[s.key] = []
        for f in round_findings:
            findings_by_story.setdefault(f.story_key, []).append(f)

        round_summary = {
            "round": round_num,
            "head": head_sha,
            "stories_reviewed": [s.key for s in round_stories],
            "batches": batch_results,
            "approved": sorted(k for k, v in round_final.items() if v.verdict == "APPROVED"),
            "changes_requested": sorted(k for k, v in round_final.items() if v.verdict == "CHANGES_REQUESTED"),
            "blocked": sorted(k for k, v in round_final.items() if v.verdict == "BLOCKED"),
            "errored": sorted(k for k, v in round_final.items() if v.verdict in ("ERROR", "MISSING")),
            "findings_count": len(round_findings),
            "integration": dict(integration),
            "integration_findings_count": len(integration_findings) if integration_report else 0,
            "tree_mutated": mutated,
            "tree_mutation_reason": mut_reason,
        }
        rounds_log.append(round_summary)

        if mutated:
            halt_reason = (
                f"read-only reviewer mutated working tree in round {round_num}: {mut_reason}. "
                "Discard or commit the edit of the reviewer before you repeat the review: "
                "the next review reads the files as they are"
            )
            print(f"batch_review: FAIL-CLOSED — {halt_reason}", flush=True)
            break

        changes_keys = sorted(k for k, v in final_verdicts.items() if v.verdict == "CHANGES_REQUESTED")
        blocked_keys = sorted(k for k, v in final_verdicts.items() if v.verdict == "BLOCKED")
        errored_keys = sorted(k for k, v in final_verdicts.items() if v.verdict in ("ERROR", "MISSING"))

        # Check if everything is clean and green!
        needs_suite_fix = suite_green is False
        outside_keys = _outside_integration_keys(
            integration_verdicts, integration_findings, config.story_keys
        )
        needs_outside_fix = any(
            not set(f.involved_keys) & set(config.story_keys) for f in integration_findings
        )
        if (
            not changes_keys
            and not blocked_keys
            and not errored_keys
            and not needs_suite_fix
            and not outside_keys
            and integration["ok"]
        ):
            print(f"batch_review: Round {round_num} — 100% APPROVED ({len(final_verdicts)} stories).", flush=True)
            break

        # Stop if auto-fix is disabled, we hit max_rounds, or nothing actionable for fix agent.
        actionable = bool(changes_keys) or needs_suite_fix or needs_outside_fix
        if not config.auto_fix or round_num >= max_rounds or not actionable:
            break

        # Run consolidated fix agent for CHANGES_REQUESTED stories (and/or red suite).
        if config.lock_owner:
            heartbeat_main_repo_lock(str(repo_path), config.lock_owner)

        actionable_findings = [
            f for k in changes_keys for f in findings_by_story.get(k, [])
        ] + integration_findings
        stories_needing_fix = [final_verdicts[k] for k in changes_keys]
        fix_prompt = build_batch_fix_prompt(
            repo_path=str(repo_path),
            target_branch=config.target_branch,
            head_sha=head_sha[:12],
            round_num=round_num,
            findings=actionable_findings,
            stories_to_fix=stories_needing_fix,
            sprint_status_path=config.sprint_status_path,
            test_command=config.test_command,
            suite_failure_output=suite_failure_output if needs_suite_fix else "",
            communication_language=config.communication_language,
            extra_rules=config.extra_rules,
        )
        (round_dir / "fix.prompt.txt").write_text(fix_prompt, encoding="utf-8")

        pre_fix_snap = snapshot_git_tree(repo_path, ignore_prefixes=ignore_prefixes)
        fix_spec = resolve_harness(
            config.fix_harness,
            command=config.fix_command,
            default_family="agy",
            field_name="fix_harness",
        )
        fix_model = config.fix_model or DEFAULT_FIX_MODELS[fix_spec.family]
        fix_harness_arg = (
            f"{fix_spec.family}:{fix_spec.command}"
            if config.fix_command and fix_spec.command != fix_spec.family
            else fix_spec.raw
        )
        print(
            f"batch_review: Round {round_num} -> running fix agent ({fix_spec.command}:{fix_model}) "
            f"for {len(changes_keys)} stories ({len(actionable_findings)} findings)...",
            flush=True,
        )
        try:
            if fix_runner is not None:
                f_rc, f_stdout, f_stderr = fix_runner(
                    fix_harness_arg, fix_model, fix_prompt, repo_path, config.fix_timeout
                )
            else:
                f_rc, f_stdout, f_stderr = default_fix_runner(
                    fix_spec.family,
                    fix_model,
                    fix_prompt,
                    repo_path,
                    config.fix_timeout,
                    command=fix_spec.command,
                )
        except subprocess.TimeoutExpired as exc:
            halt_reason = f"fix agent timed out after {_timeout_detail(exc)} in round {round_num}"
            print(f"batch_review: FAIL-CLOSED — {halt_reason}", flush=True)
            break

        (round_dir / "fix.out.txt").write_text(f_stdout + "\n", encoding="utf-8")
        if f_stderr:
            (round_dir / "fix.err.txt").write_text(f_stderr, encoding="utf-8")

        post_fix_snap = snapshot_git_tree(repo_path, ignore_prefixes=ignore_prefixes)
        if f_rc != 0:
            halt_reason = f"fix agent exited non-zero (rc={f_rc}) in round {round_num}"
            print(f"batch_review: FAIL-CLOSED — {halt_reason}", flush=True)
            break
        if post_fix_snap.head == pre_fix_snap.head:
            halt_reason = f"fix agent produced no commit in round {round_num}"
            print(f"batch_review: FAIL-CLOSED — {halt_reason}", flush=True)
            break
        if not is_ancestor(str(repo_path), pre_fix_snap.head):
            halt_reason = f"fix agent rewrote history in round {round_num}"
            print(f"batch_review: FAIL-CLOSED — {halt_reason}", flush=True)
            break
        new_dirty = sorted(post_fix_snap.status_lines - pre_fix_snap.status_lines)
        if new_dirty:
            halt_reason = f"fix agent left uncommitted changes in round {round_num}: {new_dirty[:10]}"
            print(f"batch_review: FAIL-CLOSED — {halt_reason}", flush=True)
            break

        fix_range = f"{pre_fix_snap.head}..{post_fix_snap.head}"
        fix_changed = [
            f
            for f in _git(repo_path, "diff", "--name-only", fix_range).stdout.splitlines()
            if f.strip()
        ]
        norm_ss = config.sprint_status_path.strip("/")
        if any(f.strip("/") == norm_ss for f in fix_changed):
            halt_reason = f"fix agent modified {config.sprint_status_path} in round {round_num}"
            print(f"batch_review: FAIL-CLOSED — {halt_reason}", flush=True)
            break

        fix_commits.append(post_fix_snap.head)
        round_summary["fix_commit"] = post_fix_snap.head
        round_summary["fix_changed_files"] = fix_changed

        # Deterministically verify test_command after the fix commit.
        if config.test_command:
            ok, sha, out = run_test_suite(repo_path, config.test_command, timeout=config.test_timeout)
            suite_green = ok
            verified_head = sha if ok else ""
            round_summary["post_fix_suite_green"] = ok
            if ok:
                suite_failure_output = ""
                suite_status_note = f"Post-fix test suite (`{config.test_command}`) PASSED at HEAD `{sha[:12]}`."
            else:
                suite_failure_output = out
                suite_status_note = (
                    f"Post-fix test suite (`{config.test_command}`) FAILED at HEAD `{sha[:12]}`:\n"
                    f"```\n{out[-1500:]}\n```"
                )
            print(
                f"batch_review: post-fix suite -> {'GREEN' if ok else 'RED'} at {sha[:8]}",
                flush=True,
            )

        # Next round verifies every CHANGES_REQUESTED story PLUS any previously
        # approved story whose changed files overlap the fix commit. The overlap
        # reads the batch verdict: a story that only the integration pass blocked
        # can be lifted by the next pass, and its batch approval would be stale.
        fix_changed_set = set(fix_changed)
        overlap_keys = [
            s.key
            for s in stories
            if s.key not in changes_keys
            and batch_verdicts.get(s.key)
            and batch_verdicts[s.key].verdict == "APPROVED"
            and (set(s.files_changed) & fix_changed_set)
        ]
        # If the fix was purely for a red suite or for stories outside this run
        # (0 changes_keys) and overlapped nothing, re-verify all stories whose files overlap or all stories if no file map matched.
        next_keys = sorted(set(changes_keys) | set(overlap_keys), key=_natural_key)
        if not next_keys:
            next_keys = [s.key for s in stories]
        pending_story_keys = next_keys
        # Without a valid pass in this run, the earlier findings are still open.
        prior_findings = actionable_findings + (
            [] if integration_verdicts else [_open_finding(f) for f in open_before]
        )
        fix_commit_range = f"{pre_fix_snap.head[:12]}..{post_fix_snap.head[:12]}"

    # Fail closed on the integration pass. An earlier halt keeps its own reason.
    if not halt_reason:
        outside_keys = _outside_integration_keys(
            integration_verdicts, integration_findings, config.story_keys
        )
        if not integration["ok"]:
            halt_reason = str(integration["reason"])
        elif outside_keys:
            halt_reason = (
                "integration pass has open findings only on stories outside this review: "
                + ", ".join(outside_keys)
            )
        if halt_reason:
            print(f"batch_review: FAIL-CLOSED: {halt_reason}", file=sys.stderr, flush=True)

    # Categorize final verdicts.
    approved = sorted(k for k, v in final_verdicts.items() if v.verdict == "APPROVED")
    changes_requested = sorted(k for k, v in final_verdicts.items() if v.verdict == "CHANGES_REQUESTED")
    blocked = sorted(k for k, v in final_verdicts.items() if v.verdict == "BLOCKED")
    errored = sorted(k for k, v in final_verdicts.items() if v.verdict in ("ERROR", "MISSING"))
    non_approved = sorted(set(config.story_keys) - set(approved))

    # Open findings belong to stories still not APPROVED (preserving findings
    # from earlier rounds for stories like BLOCKED that were not re-reviewed).
    open_findings = [
        asdict(f)
        for k in sorted(non_approved, key=_natural_key)
        for f in findings_by_story.get(k, [])
    ]
    non_blocking_findings = [
        asdict(f)
        for k in sorted(approved, key=_natural_key)
        for f in findings_by_story.get(k, [])
    ]

    # A commit that no pass reviewed, for example of a fix agent that halted the
    # run, leaves the pass pending.
    metadata["integration_pending"] = metadata["integration_pending"] or integration_pass_is_due(
        repo_path, metadata, config.sprint_status_path, config.story_keys
    )

    # Promote approved stories ONLY when no fail-closed halt occurred and any
    # executed suite check passed.
    can_promote = (
        config.promote_approved
        and bool(approved)
        and not halt_reason
        and suite_green is not False
    )
    promoted_done: list[str] = []
    promote_error = ""
    if can_promote:
        if config.lock_owner:
            heartbeat_main_repo_lock(str(repo_path), config.lock_owner)
        promoted_done, promote_error = promote_approved_stories(
            repo_path,
            config.sprint_status_path,
            approved,
            epic_key=epic_key,
        )
        if promote_error:
            halt_reason = f"failed to promote approved stories in sprint-status: {promote_error}"
            print(f"batch_review: FAIL-CLOSED — {halt_reason}", flush=True)

    still_pending_review = sorted(set(config.story_keys) - set(promoted_done))
    all_approved = (
        not non_approved
        and not halt_reason
        and suite_green is not False
        and (not config.promote_approved or set(promoted_done) == set(config.story_keys))
    )

    final_head = _git_out(repo_path, "rev-parse", "HEAD")
    suite_status = (
        "VERDE" if suite_green is True else ("VERMELHA" if suite_green is False else "delegada ao verify_epic")
    )
    summary = {
        "ran": True,
        "all_approved": all_approved,
        "total_stories": len(config.story_keys),
        "approved": approved,
        "changes_requested": changes_requested,
        "blocked": blocked,
        "errored": errored,
        "promoted_done": promoted_done,
        "pending_review": still_pending_review,
        "fix_commits": fix_commits,
        "rounds": rounds_log,
        "verdicts": {k: asdict(v) for k, v in sorted(final_verdicts.items(), key=lambda kv: _natural_key(kv[0]))},
        "open_findings": open_findings,
        "non_blocking_findings": non_blocking_findings,
        "integration": integration,
        "integration_base": metadata["integration_base"],
        "integration_inherited": (
            [str(run_dir) for run_dir, _ in inherited]
            if config.integration_pass and not base_error
            else []
        ),
        "integration_findings": [asdict(f) for f in integration_findings],
        "suite_green": suite_green,
        "suite_status": suite_status,
        "verified_head": verified_head,
        "final_head": final_head,
        "halt_reason": halt_reason,
        "dirty_at_start": dirty_at_start,
        "rerun_command": (
            render_rerun_command(
                replace(config, run_base_head=metadata["base_head"]), out_dir, still_pending_review
            )
            if still_pending_review
            else ""
        ),
    }
    if own_record_ok:
        _write_json_atomic(metadata_path, metadata)

    report_path = out_dir / "batch-review-report.md"
    summary_path = out_dir / "batch-review-summary.json"
    report_path.write_text(render_consolidated_report(summary), encoding="utf-8")
    _write_json_atomic(summary_path, summary)
    summary["report_path"] = str(report_path)
    summary["summary_path"] = str(summary_path)
    return summary


# ---------------------------------------------------------------------------
# Standalone CLI
# ---------------------------------------------------------------------------


def build_cli_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(
        prog="bmad-epic-waves-batch-review",
        description="Run deferred cross-model parallel batch review over merged BMAD stories.",
    )
    p.add_argument("--repo", required=True, help="Target git repository path")
    p.add_argument(
        "--stories",
        required=True,
        help="Comma-separated story keys (or 'from-sprint-status' to review all stories currently in status 'review')",
    )
    p.add_argument("--sprint-status", default="_bmad-output/implementation-artifacts/sprint-status.yaml")
    p.add_argument("--impl-dir", default="_bmad-output/implementation-artifacts")
    p.add_argument("--target", default="main")
    p.add_argument(
        "--base-head",
        default="",
        help="Commit before the first merge of the run (default: the base in the run metadata)",
    )
    p.add_argument(
        "--output-dir",
        default="",
        help=f"Review directory; its {RUN_METADATA_NAME} tells which run this review continues",
    )
    p.add_argument(
        "--providers",
        default="",
        help="Comma-separated pool harnesses, e.g. 'claude,claude-b,codex', or a JSON list of provider objects",
    )
    p.add_argument(
        "--fallback-providers", default="", help="Fallback-only providers, same format as --providers"
    )
    p.add_argument("--review-harness", default="agy")
    p.add_argument("--review-harness-command", default="")
    p.add_argument("--review-model", default="")
    p.add_argument("--fallback-harness", default="")
    p.add_argument("--fallback-harness-command", default="")
    p.add_argument("--fallback-model", default="")
    p.add_argument("--fix-harness", default="agy")
    p.add_argument("--fix-harness-command", default="")
    p.add_argument("--fix-model", default="")
    p.add_argument("--fix-timeout", type=int, default=3600)
    p.add_argument("--max-stories", type=int, default=4)
    p.add_argument("--max-parallel", type=int, default=4)
    p.add_argument("--max-rounds", type=int, default=2)
    p.add_argument("--no-auto-fix", action="store_true")
    p.add_argument("--no-promote", action="store_true")
    p.add_argument(
        "--no-integration-pass",
        action="store_true",
        help="Skip the review of defects between the stories of the run",
    )
    p.add_argument(
        "--defer-tests", action="store_true",
        help="Say that the stories did not run the full suite. --test-command always runs before the review",
    )
    p.add_argument("--test-command", default="")
    p.add_argument("--test-timeout", type=int, default=1800)
    p.add_argument("--lang", default="Português")
    p.add_argument("--extra-rules", default="", help="Extra review rules of the repository")
    return p


def _parse_provider_list(text: str) -> list[str | dict]:
    if not text.strip().startswith("["):
        return [p.strip() for p in text.split(",") if p.strip()]
    try:
        return json.loads(text)
    except ValueError as exc:
        raise ValueError(f"invalid JSON provider list: {exc}") from exc


def _find_recorded_run(
    paths: Iterable[Path], story_keys: Sequence[str], base_head: str
) -> Path | None:
    """Return the directory of the only recorded run in ``paths`` that has these stories.

    ``base_head`` chooses between several matches. Without exactly one, the
    choice belongs to the user: a wrong one would skip an open integration verdict.
    """
    runs = [(path.parent, load_run_metadata(path) or {}) for path in sorted(paths)]
    found = [(d, meta) for d, meta in runs if set(story_keys) & set(meta.get("story_keys", []))]
    if len(found) > 1:
        same_base = [(d, meta) for d, meta in found if base_head and meta["base_head"] == base_head]
        if len(same_base) != 1:
            raise ValueError(
                "more than one review run matches these stories; choose one with --output-dir "
                "and --base-head: " + ", ".join(str(d) for d, _ in found)
            )
        found = same_base
    return found[0][0] if found else None


def _resolve_cli_run(
    repo: Path, base_arg: str, output_arg: str, story_keys: Sequence[str]
) -> tuple[str, str, dict | None]:
    """Return ``(base, output dir, run metadata)`` of the run that the CLI continues."""
    base = base_arg.strip()
    if base:
        base = branch_tip(repo, base) or ""
        if not base:
            raise ValueError(f"--base-head {base_arg!r} is not a commit of {repo}")
    if output_arg:
        # A run writes to a subdirectory when another run is pending in this one.
        out_dir = (repo / output_arg).resolve()
        paths = [*out_dir.glob(RUN_METADATA_NAME), *out_dir.glob(f"*/{RUN_METADATA_NAME}")]
        out_dir = _find_recorded_run(paths, story_keys, base) or out_dir
    else:
        # Every base and epic key: the CLI does not know those of the workflow run.
        paths = _review_output_root(repo).glob(f"*/*/{RUN_METADATA_NAME}")
        out_dir = _find_recorded_run(paths, story_keys, base)
    if out_dir is None:
        if not base:
            return "", "", None
        epics = sorted({_epic_prefix(k) for k in story_keys}, key=_natural_key)
        epic_key = ("epic-" if len(epics) == 1 else "epics-") + "-".join(epics)
        out_dir = default_review_output_dir(repo, epic_key, base)
    path = out_dir / RUN_METADATA_NAME
    metadata = load_run_metadata(path)
    recorded = metadata["base_head"] if metadata else ""
    if base and recorded and base != recorded:
        raise ValueError(
            f"--base-head {base} differs from the base {recorded} in {path}. "
            f"Correct or omit the option. {DELETE_RECORD_ACTION}"
        )
    return base or recorded, str(out_dir), metadata


def main(argv: Sequence[str] | None = None) -> int:
    args = build_cli_parser().parse_args(argv)
    try:
        cfg = _cli_config(args)
    except ValueError as exc:
        print(f"batch_review: error: {exc}", file=sys.stderr)
        return 2
    summary = execute_batch_review(cfg)
    print(
        f"Batch review complete: approved={len(summary['approved'])}/{summary['total_stories']} "
        f"promoted={len(summary['promoted_done'])} report={summary['report_path']}"
    )
    return 0 if summary["all_approved"] else 1


def _cli_config(args: argparse.Namespace) -> BatchReviewConfig:
    """Build the review config; raise ``ValueError`` when the arguments or metadata are invalid."""
    redacted = [
        f"--{name.replace('_', '-')}"
        for name in (
            "test_command", "extra_rules", "fix_harness_command", "providers", "fallback_providers"
        )
        if REDACTED in str(getattr(args, name) or "")
    ]
    if redacted:
        raise ValueError(f"replace {REDACTED} in {', '.join(redacted)} with the real value")
    repo = Path(args.repo).resolve()

    if args.stories.strip().lower() == "from-sprint-status":
        ss = yaml.safe_load((repo / args.sprint_status).read_text(encoding="utf-8")) or {}
        dev = ss.get("development_status", {}) or {}
        story_keys = [
            k
            for k, v in dev.items()
            if not re.match(r"^epic-\w+(-retrospective)?$", k)
            and (v if isinstance(v, str) else (v.get("status") if isinstance(v, dict) else "")).lower() == "review"
        ]
    else:
        story_keys = [k.strip() for k in args.stories.split(",") if k.strip()]

    base_head, output_dir, metadata = _resolve_cli_run(
        repo, args.base_head, args.output_dir, story_keys
    )
    pass_due = bool(metadata) and integration_pass_is_due(
        repo, metadata, args.sprint_status, story_keys
    )
    # execute_batch_review inherits these runs, and warns when the pass is off.
    run_dir = Path(output_dir) if output_dir else None
    inherits = bool(
        _pending_runs(repo, run_dir, run_dir and run_dir / RUN_METADATA_NAME, story_keys)
    )
    integration_pass = not args.no_integration_pass
    warning = ""
    if metadata is None:
        warning = f"no recorded run was found for these stories in {output_dir or 'the default directory'}"
        batches = plan_review_batches(
            discover_story_review_inputs(repo, story_keys, args.impl_dir, base_head),
            max_stories=args.max_stories,
        )
        if (
            not integration_pass
            or not inherits
            and (len(batches) < 2 or _resolve_integration_base(repo, [("--base-head", base_head)])[1])
        ):
            warning += "; the integration pass will not run"
    elif pass_due and not integration_pass:
        warning = (
            "the integration pass of this run is still pending, and --no-integration-pass skips it"
        )
    elif integration_pass and not (base_head or pass_due or inherits):
        warning = "the integration pass will not run: no --base-head and no base in the run metadata"
    if warning:
        print(f"batch_review: WARNING: {warning}", file=sys.stderr)
    # Without a base the pass can only fail. Let it fail when a recorded run needs it.
    integration_pass = integration_pass and (bool(base_head) or pass_due or inherits)

    pools, fallbacks = resolve_review_providers(
        review_harness=args.review_harness,
        review_model=args.review_model,
        review_harness_command=args.review_harness_command,
        batch_review_providers=_parse_provider_list(args.providers),
        review_fallback_harness=args.fallback_harness,
        review_fallback_model=args.fallback_model,
        review_fallback_command=args.fallback_harness_command,
        max_parallel=args.max_parallel,
    )
    fallbacks += [
        normalize_provider_spec(p, default_workers=args.max_parallel)
        for p in _parse_provider_list(args.fallback_providers)
    ]

    return BatchReviewConfig(
        repo_path=str(repo),
        story_keys=story_keys,
        sprint_status_path=args.sprint_status,
        implementation_artifacts_dir=args.impl_dir,
        target_branch=args.target,
        run_base_head=base_head,
        output_dir=output_dir,
        providers=pools,
        fallback_providers=fallbacks,
        fix_harness=args.fix_harness,
        fix_command=args.fix_harness_command,
        fix_model=args.fix_model,
        fix_timeout=args.fix_timeout,
        max_stories_per_batch=args.max_stories,
        max_parallel=args.max_parallel,
        max_rounds=args.max_rounds,
        auto_fix=not args.no_auto_fix and args.max_rounds >= 2,
        defer_tests=args.defer_tests,
        test_command=args.test_command,
        test_timeout=args.test_timeout,
        communication_language=args.lang,
        extra_rules=args.extra_rules,
        promote_approved=not args.no_promote,
        integration_pass=integration_pass,
        integration_force=pass_due,
        integration_story_keys=list(metadata["story_keys"]) if metadata else [],
    )


if __name__ == "__main__":
    raise SystemExit(main())
