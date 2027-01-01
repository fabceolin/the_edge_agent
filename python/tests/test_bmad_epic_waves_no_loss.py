"""A run must not lose the work of the user or of a story, and must say how it ended.

Every test uses real git repositories. The agents are stubs.
"""

from __future__ import annotations

import shutil
import subprocess
import tempfile
from pathlib import Path

import pytest
import yaml

from the_edge_agent import YAMLEngine
from the_edge_agent.bmad_epic_waves_integrate import prepare_worktree, read_receipt, write_receipt

from test_bmad_epic_waves_batch_review import commit_file, git, run_node
from test_bmad_epic_waves_safety_nets import graph_state, init_repo

ROOT = Path(__file__).parents[2]
WORKFLOW = ROOT / "examples/workflows/bmad-epic-waves.yaml"
KEY = "36-1-base"


@pytest.fixture(autouse=True)
def own_temp_dir(tmp_path: Path, monkeypatch) -> None:
    """The workflow writes its plans below the temporary directory, which a real run also uses."""
    own = tmp_path / "tmp"
    own.mkdir()
    monkeypatch.setattr(tempfile, "tempdir", str(own))


@pytest.fixture
def repo(tmp_path: Path) -> Path:
    return init_repo(tmp_path / "repo")


def git_rc(repo: Path, *args: str) -> int:
    return subprocess.run(["git", *args], cwd=repo, capture_output=True, check=False).returncode


# ---------------------------------------------------------------------------
# Conditions of the workflow, in the real YAML engine
# ---------------------------------------------------------------------------


def run_workflow_part(tmp_path: Path, repo: Path, state: dict, agent: str = "") -> tuple[dict, list[str]]:
    """Run the real nodes from the merge to the status, and return the state and the nodes."""
    spec = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))
    names = [n["name"] for n in spec["nodes"]]
    kept = spec["nodes"][names.index("merge_worktrees") : names.index("mark_done") + 1]
    ends = [
        {"name": name, "run": f"return {{'end': {name!r}}}", "goto": "__end__"}
        for name in ("batch_review", "verify_epic", "summary")
    ]
    stub = tmp_path / "agent.sh"
    stub.write_text(f"#!/bin/sh\ncat > /dev/null\ntouch '{tmp_path}/agent-ran'\ncd '{repo}' || exit 1\n{agent}\n")
    stub.chmod(0o755)
    graph = YAMLEngine().load_from_dict({
        "name": "part",
        "state_schema": spec["state_schema"],
        "settings": spec["settings"],
        "nodes": [*kept, *ends],
        "edges": [
            {"from": "__start__", "to": "merge_worktrees"},
            {"from": "migration_dag", "to": "mark_done"},
        ],
    })
    visited, final = [], {}
    initial = {
        "repo_path": str(repo), "epic_key": "epic-36", "target_branch": "main",
        "dev_harness": "agy", "dev_harness_family": "agy", "dev_harness_command": str(stub), **state,
    }
    for event in graph.compile().stream(initial):
        assert event["type"] != "error", event
        if event["type"] == "state":
            visited.append(event["node"])
        if event["type"] == "final":
            final = event["state"]
    return final, visited


def story(repo: Path, tmp_path: Path, key: str, files: dict[str, str]) -> dict:
    wt = tmp_path / f"wt-{key}"
    git(repo, "worktree", "add", "-b", f"story/{key}", str(wt), "main")
    for name, content in files.items():
        commit_file(wt, name, content, f"story {key}")
    return {"key": key, "branch": f"story/{key}", "path": str(wt)}


def test_no_pending_conflict_starts_no_agent_and_keeps_the_edits_of_the_user(repo, tmp_path) -> None:
    worktrees = [story(repo, tmp_path, KEY, {"story.py": "S = 1\n"})]
    # The hook edits a tracked file right after the merge, as the user can do.
    hook = repo / ".git/hooks/post-merge"
    hook.parent.mkdir(exist_ok=True)
    hook.write_text("#!/bin/sh\necho 'edit of the user' > base.txt\n")
    hook.chmod(0o755)
    state, visited = run_workflow_part(tmp_path, repo, {
        "worktrees": worktrees, "run_waves_results": {"succeeded": [KEY]}, "test_command": "false",
    })
    assert visited[:3] == ["merge_worktrees", "migration_dag", "mark_done"]
    assert not (tmp_path / "agent-ran").exists()
    assert (repo / "base.txt").read_text() == "edit of the user\n"
    assert state["merged_ok"] == [KEY]


@pytest.mark.parametrize("marked, end", [([], "verify_epic"), ([KEY], "batch_review")])
def test_only_a_story_in_review_starts_the_batch_review(repo, tmp_path, marked, end) -> None:
    commit_file(repo, "ss.yaml", f"development_status:\n  {KEY}: ready-for-dev\n", "status")
    receipts = tmp_path / "receipts"
    if marked:
        write_receipt(receipts, {"key": KEY, "stage": "story", "final_status": "manual_review"})
    state, _ = run_workflow_part(tmp_path, repo, {
        "worktrees": [story(repo, tmp_path, KEY, {"story.py": "S = 1\n"})],
        "run_waves_results": {"succeeded": [KEY]}, "candidates": [{"key": KEY}],
        "sprint_status_path": "ss.yaml", "receipts_dir": str(receipts), "review_mode": "batch_end",
    })
    assert state["marked_review"] == marked
    assert state["end"] == end


def test_no_condition_of_the_workflow_reads_a_list_or_a_dict_as_a_boolean() -> None:
    spec = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))
    containers = [k for k, t in spec["state_schema"].items() if str(t) in ("list", "dict")]
    for node in spec["nodes"]:
        for rule in node.get("goto") if isinstance(node.get("goto"), list) else []:
            for name in containers:
                if f"'{name}'" in rule.get("if", ""):
                    assert f"(state.get('{name}') or []) | length > 0" in rule["if"], node["name"]


def two_conflicting_stories(repo: Path, tmp_path: Path) -> dict:
    """Two stories add different lines at the same place: the eligible conflict."""
    commit_file(repo, "shared.py", "a = 1\nb = 2\n", "shared")
    worktrees = [
        story(repo, tmp_path, "36-1-one", {"shared.py": "a = 1\none = 1\nb = 2\n"}),
        story(repo, tmp_path, "36-2-two", {"shared.py": "a = 1\ntwo = 2\nb = 2\n"}),
    ]
    return {
        "worktrees": worktrees, "auto_resolve_conflicts": True,
        "run_waves_results": {"succeeded": ["36-1-one", "36-2-two"]},
    }


RESOLVE = """git merge --no-ff story/36-2-two > /dev/null
printf 'a = 1\\none = 1\\ntwo = 2\\nb = 2\\n' > shared.py
git add shared.py && git commit -q --no-edit
echo '36-2-two: RESOLVED'"""


def test_pending_conflict_still_reaches_the_agent(repo, tmp_path) -> None:
    state, visited = run_workflow_part(
        tmp_path, repo, {**two_conflicting_stories(repo, tmp_path), "test_command": "true"}, RESOLVE
    )
    assert {"prep_resolution", "resolve_conflicts", "verify_resolution"} <= set(visited)
    assert state["merged_ok"] == ["36-1-one", "36-2-two"]


def test_refused_rollback_discards_nothing_and_stops_the_run(repo, tmp_path) -> None:
    # The user edits a file of the resolution while the suite runs.
    state, visited = run_workflow_part(
        tmp_path, repo,
        {**two_conflicting_stories(repo, tmp_path), "test_command": "echo '# mine' >> shared.py; false"},
        RESOLVE,
    )
    assert "# mine" in (repo / "shared.py").read_text()
    assert visited[-1] == "summary" and "mark_done" not in visited
    assert state["rollback_ok"] is False
    assert state["merge_conflicts"] == ["36-2-two"]
    assert f"git reset --keep {state['post_merge_head']}" in state["rollback_note"]
    assert "shared.py" in state["rollback_note"]


def test_rollback_keeps_an_edit_in_another_file(repo, tmp_path) -> None:
    state, visited = run_workflow_part(
        tmp_path, repo,
        {**two_conflicting_stories(repo, tmp_path), "test_command": "echo mine > base.txt; false"},
        RESOLVE,
    )
    assert (repo / "base.txt").read_text() == "mine\n"
    assert git(repo, "rev-parse", "HEAD") == state["post_merge_head"]
    assert state["rollback_ok"] is True
    assert "mark_done" in visited


def test_open_merge_is_saved_before_the_abort(repo, tmp_path) -> None:
    # The agent leaves its merge open, and the user stages an edit during it.
    agent = "git merge --no-ff story/36-2-two > /dev/null\necho staged > base.txt\ngit add base.txt"
    state, _ = run_workflow_part(
        tmp_path, repo, {**two_conflicting_stories(repo, tmp_path), "test_command": "true"}, agent
    )
    assert state["rollback_ok"] is True
    assert git_rc(repo, "rev-parse", "-q", "--verify", "MERGE_HEAD") != 0
    ref = git(repo, "for-each-ref", "--format=%(refname)", "refs/heads/recovery/epic-36/uncommitted")
    assert git(repo, "show", f"{ref}:base.txt") == "staged"


def test_verify_resolution_without_pending_work_touches_nothing(repo, tmp_path) -> None:
    old = git(repo, "rev-parse", "HEAD")
    commit_file(repo, "later.py", "L = 1\n", "later")
    head = git(repo, "rev-parse", "HEAD")
    (repo / "base.txt").write_text("mine\n")
    result = run_node("bmad-epic-waves", "verify_resolution", {
        "repo_path": str(repo), "pending_resolution": [], "post_merge_head": old,
        "test_command": f"touch {tmp_path}/suite-ran; false",
    })
    assert result == {}
    assert not (tmp_path / "suite-ran").exists()
    assert (repo / "base.txt").read_text() == "mine\n"
    assert git(repo, "rev-parse", "HEAD") == head


# ---------------------------------------------------------------------------
# Worktrees with uncommitted files
# ---------------------------------------------------------------------------


def prepare(repo: Path, wt: Path, receipts: Path) -> dict:
    return prepare_worktree(str(repo), KEY, f"story/{KEY}", str(wt), "main", str(receipts))


@pytest.mark.parametrize("name", ["base.txt", "new.py"])
def test_prepare_keeps_uncommitted_files_of_a_branch_without_commits(repo, tmp_path, name) -> None:
    wt, receipts = tmp_path / "wt", tmp_path / "receipts"
    assert prepare(repo, wt, receipts)["status"] == "prepared"
    git(repo, "config", "status.showUntrackedFiles", "no")
    (wt / name).write_text("only copy\n")
    receipt = prepare(repo, wt, receipts)
    assert receipt["status"] == "worktree_not_reusable"
    assert (wt / name).read_text() == "only copy\n"
    assert read_receipt(receipts, KEY, "prepare") == receipt
    for text in (str(wt), name, "Commit the files", "git worktree remove"):
        assert text in receipt["notes"]
    # Both ways of the message work.
    git(wt, "add", name)
    git(wt, "commit", "-m", "saved")
    assert prepare(repo, wt, receipts)["status"] == "resumed"
    git(repo, "worktree", "remove", "--force", str(wt))
    git(repo, "branch", "-D", f"story/{KEY}")
    assert prepare(repo, wt, receipts)["status"] == "prepared"


def test_prepare_still_recycles_a_clean_worktree(repo, tmp_path) -> None:
    wt, receipts = tmp_path / "wt", tmp_path / "receipts"
    prepare(repo, wt, receipts)
    commit_file(repo, "sibling.py", "S = 1\n", "sibling")
    assert prepare(repo, wt, receipts)["status"] == "prepared"
    assert (wt / "sibling.py").exists()


@pytest.mark.parametrize("case", ["plain directory", "broken worktree", "detached commit", "elsewhere"])
def test_prepare_never_deletes_what_it_cannot_prove_safe(repo, tmp_path, case) -> None:
    wt, receipts = tmp_path / "wt", tmp_path / "receipts"
    kept = wt / "keep.txt"
    if case == "plain directory":
        wt.mkdir()
        kept.write_text("mine\n")
    else:
        old = tmp_path / "old" if case == "elsewhere" else wt
        prepare(repo, old, receipts)
        kept = old / "keep.txt"
        kept.write_text("mine\n")
        if case == "broken worktree":
            (wt / ".git").unlink()
        elif case == "detached commit":
            git(wt, "checkout", "--detach")
            git(wt, "add", "keep.txt")
            git(wt, "commit", "-m", "detached")
    receipt = prepare(repo, wt, receipts)
    assert receipt["status"] == "worktree_not_reusable"
    assert str(kept.parent) in receipt["notes"]
    assert kept.read_text() == "mine\n"


def test_prepare_accepts_an_empty_directory(repo, tmp_path) -> None:
    (tmp_path / "wt").mkdir()
    assert prepare(repo, tmp_path / "wt", tmp_path / "receipts")["status"] == "prepared"


def test_batch_merge_mode_stops_only_the_story_with_uncommitted_files(repo, tmp_path) -> None:
    state = graph_state(
        repo, "DEPS: none", dry_run=False, integrate_in_flight=False,
        worktree_base=str(tmp_path / "worktrees"), receipts_dir=str(tmp_path / "receipts"),
    )
    paths = {w["key"]: Path(w["path"]) for w in run_node("bmad-epic-waves", "build_waves", state)["worktrees"]}
    dirty, clean = list(paths)[:2]
    (paths[dirty] / "work.py").write_text("only copy\n")
    result = run_node("bmad-epic-waves", "build_waves", state)
    assert (paths[dirty] / "work.py").read_text() == "only copy\n"
    commands = {
        key: next(l for l in Path(result["dot_path"]).read_text().splitlines() if f'label="{key}"' in l)
        for key in (dirty, clean)
    }
    assert " prepare " in commands[dirty] and " merge " not in commands[dirty]
    assert " prepare " not in commands[clean]


def escalate(repo: Path, wt: Path, receipts: Path, monkeypatch) -> tuple[dict, list]:
    real, dispatched = subprocess.run, []

    def no_agents(command, **kwargs):
        if "--from-dot" in command:
            dispatched.append(command)
            return subprocess.CompletedProcess(command, 1, stdout="", stderr=f"Failed: {KEY}\n")
        return real(command, **kwargs)

    with monkeypatch.context() as patch:
        patch.setattr(subprocess, "run", no_agents)
        result = run_node("bmad-epic-waves", "escalate_failed", {
            "repo_path": str(repo), "target_branch": "main", "epic_key": "epic-no-loss-test",
            "run_waves_results": {"all_ok": False, "failed": [KEY]},
            "worktrees": [{"key": KEY, "branch": f"story/{KEY}", "path": str(wt)}],
            "story_routes": {KEY: "small"}, "tea_bin": "tea", "subgraph_path": "story.yaml",
            "dot_payloads": {KEY: {"repo_path": str(wt), "receipts_dir": str(receipts)}},
        })
    return result, dispatched


def test_retry_saves_every_uncommitted_file_first(repo, tmp_path, monkeypatch) -> None:
    commit_file(repo, "gone.txt", "g\n", "gone")
    commit_file(repo, ".gitignore", "*.log\n", "ignore")
    wt, receipts = tmp_path / "wt", tmp_path / "receipts"
    prepare(repo, wt, receipts)
    commit_file(wt, "done.py", "D = 1\n", "partial work")
    tip = git(wt, "rev-parse", "HEAD")
    (wt / "base.txt").write_text("edited\n")
    (wt / "gone.txt").unlink()
    (wt / "x.log").write_text("ignored\n")
    names = ["dir/a b.py", "ação\nnova.py", "--force"]
    for name in names:
        (wt / name).parent.mkdir(exist_ok=True)
        (wt / name).write_text(f"{name}\n")
    (wt / "staged.py").write_text("staged\n")
    git(wt, "add", "staged.py")

    result, dispatched = escalate(repo, wt, receipts, monkeypatch)

    assert dispatched and [e["key"] for e in result["escalations"]] == [KEY]
    assert git(wt, "status", "--porcelain") == ""
    ref = git(repo, "for-each-ref", "--format=%(refname)", f"refs/heads/attempt/{KEY}")
    assert git(repo, "rev-parse", f"{ref}^") == tip
    assert git(repo, "show", f"{ref}:base.txt") == "edited"
    assert git(repo, "show", f"{ref}:staged.py") == "staged"
    for name in names:
        assert git(repo, "show", f"{ref}:{name}") == name
    listed = git(repo, "ls-tree", "-r", "--name-only", ref).splitlines()
    assert "done.py" in listed and "gone.txt" not in listed and "x.log" not in listed


def test_retry_never_cleans_a_worktree_that_prepare_refused(repo, tmp_path, monkeypatch, capsys) -> None:
    wt, receipts = tmp_path / "wt", tmp_path / "receipts"
    prepare(repo, wt, receipts)
    (wt / "work.py").write_text("only copy\n")
    prepare(repo, wt, receipts)
    result, dispatched = escalate(repo, wt, receipts, monkeypatch)
    assert result == {"escalations": []} and not dispatched
    assert (wt / "work.py").read_text() == "only copy\n"


def test_retry_does_not_start_when_the_files_cannot_be_saved(repo, tmp_path, monkeypatch) -> None:
    wt, receipts = tmp_path / "wt", tmp_path / "receipts"
    prepare(repo, wt, receipts)
    (wt / "work.py").write_text("only copy\n")
    (repo / ".git/refs/heads/attempt").write_text("blocks the ref namespace")
    result, dispatched = escalate(repo, wt, receipts, monkeypatch)
    assert result == {"escalations": []} and not dispatched
    assert (wt / "work.py").read_text() == "only copy\n"


# ---------------------------------------------------------------------------
# End of an incomplete run
# ---------------------------------------------------------------------------


def test_summary_separates_failed_blocked_and_conflicting_stories(repo, tmp_path, capsys) -> None:
    receipts = tmp_path / "receipts"
    commit_file(repo, "shared.py", "a = 1\n", "shared")
    worktrees = [
        story(repo, tmp_path, "36-1-ok", {"shared.py": "a = 2\n"}),
        story(repo, tmp_path, "36-2-conflict", {"shared.py": "a = 3\n"}),
        story(repo, tmp_path, "36-3-failed", {}),
        story(repo, tmp_path, "36-4-refused", {}),
        {"key": "36-5-blocked", "branch": "story/36-5-blocked", "path": str(tmp_path / "none")},
    ]
    write_receipt(receipts, {
        "key": "36-4-refused", "stage": "prepare", "status": "worktree_not_reusable", "notes": "Commit the files",
    })
    keys = [w["key"] for w in worktrees]
    state = {
        "repo_path": str(repo), "epic_num": "36", "epic_key": "epic-36", "worktrees": worktrees,
        "receipts_dir": str(receipts), "candidates": [{"key": k} for k in [*keys, "36-6-external"]],
        "blocked_stories": ["36-6-external"],
        "run_waves_results": {
            "succeeded": keys[:2], "failed": keys[2:4], "dependency_blocked": keys[4:],
        },
    }
    merged = run_node("bmad-epic-waves", "merge_worktrees", state)
    assert merged["merge_conflicts"] == keys[1:]  # still every story that did not integrate
    kinds = {k: v["kind"] for k, v in merged["unmerged_reasons"].items()}
    assert kinds == {keys[1]: "conflict", keys[2]: "failed", keys[3]: "failed", keys[4]: "blocked"}
    out = capsys.readouterr().out
    assert "2 com falha, 1 bloqueadas, 1 em conflito(N1)" in out

    state |= merged | {"marked_done": ["36-1-ok"]}
    state |= run_node("bmad-epic-waves", "verify_epic", state)
    capsys.readouterr()
    assert run_node("bmad-epic-waves", "summary", state)["final_status"] == "incomplete"
    out = capsys.readouterr().out
    assert "EXECUÇÃO INCOMPLETA" in out and "CONCLUÍDO" not in out
    failed = out.index("Stories que falharam:")
    blocked = out.index("Stories bloqueadas por uma dependência que falhou:")
    conflict = out.index("Conflitos de merge:")
    assert failed < out.index("  36-3-failed:") < out.index("Commit the files") < blocked
    assert blocked < out.index("  36-5-blocked:") < conflict < out.index("  36-2-conflict: shared.py")
    assert "Outras stories" not in out


def test_dirty_target_is_not_reported_as_a_conflict(repo, tmp_path) -> None:
    worktrees = [story(repo, tmp_path, KEY, {"s.py": "S = 1\n"})]
    (repo / "base.txt").write_text("mine\n")
    merged = run_node("bmad-epic-waves", "merge_worktrees", {
        "repo_path": str(repo), "worktrees": worktrees, "run_waves_results": {"succeeded": [KEY]},
    })
    assert merged["merge_conflicts"] == [KEY]
    assert merged["unmerged_reasons"][KEY]["kind"] == "not_merged"


def test_complete_run_keeps_its_banner(capsys) -> None:
    assert run_node("bmad-epic-waves", "summary", {"all_done": True})["final_status"] == "completed"
    out = capsys.readouterr().out
    assert "ÉPICO CONCLUÍDO" in out and "INCOMPLETA" not in out


def test_refused_rollback_reaches_the_summary(capsys) -> None:
    run_node("bmad-epic-waves", "summary", {
        "rollback_note": "rollback recusado: git reset --keep abc", "merged_ok": [KEY], "run_base_head": "f00",
        "unmerged_reasons": {"36-2-x": {"kind": "conflict", "reason": "suíte vermelha"}},
    })
    out = capsys.readouterr().out
    assert "git reset --keep abc" in out and KEY in out and "--base-head f00" in out
    assert "  36-2-x: suíte vermelha" in out


def test_abort_without_the_lock_names_the_stories_that_already_merged(tmp_path, capsys) -> None:
    write_receipt(tmp_path, {"key": KEY, "stage": "merge", "status": "merged"})
    run_node("bmad-epic-waves", "abort_lock_after_dev", {
        "receipts_dir": str(tmp_path), "lock_reason": "lock_timeout",
        "worktrees": [{"key": KEY}, {"key": "36-2-x"}],
    })
    out = capsys.readouterr().out
    assert "NADA" not in out
    assert f"durante a execução: {KEY}\n" in out and "mantidas: 36-2-x\n" in out


# ---------------------------------------------------------------------------
# A worktree directory that somebody deleted
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("moved", [False, True])
def test_deleted_directory_does_not_lose_the_commits(repo, tmp_path, moved) -> None:
    def build(base: str) -> dict:
        return run_node("bmad-epic-waves", "build_waves", graph_state(
            repo, "DEPS: none", dry_run=False, integrate_in_flight=False,
            worktree_base=str(tmp_path / base), receipts_dir=str(tmp_path / "receipts"),
        ))["worktrees"][0]

    first = build("one")
    commit_file(Path(first["path"]), "work.py", "W = 1\n", "work")
    tip = git(repo, "rev-parse", first["branch"])
    shutil.rmtree(first["path"])
    second = build("two" if moved else "one")
    assert second["reused"] is True
    assert git(repo, "rev-parse", first["branch"]) == tip
    assert (Path(second["path"]) / "work.py").exists()


def test_prepare_attaches_the_branch_of_a_deleted_directory(repo, tmp_path) -> None:
    wt, receipts = tmp_path / "wt", tmp_path / "receipts"
    prepare(repo, wt, receipts)
    commit_file(wt, "work.py", "W = 1\n", "work")
    shutil.rmtree(wt)
    assert prepare(repo, wt, receipts)["status"] == "resumed"
    assert (wt / "work.py").exists()


def test_batch_merge_mode_keeps_a_worktree_at_another_path(repo, tmp_path) -> None:
    def build(base: str) -> dict:
        return run_node("bmad-epic-waves", "build_waves", graph_state(
            repo, "DEPS: none", dry_run=False, integrate_in_flight=False,
            worktree_base=str(tmp_path / base), receipts_dir=str(tmp_path / "receipts"),
        ))["worktrees"][0]

    work = Path(build("one")["path"]) / "work.py"
    work.write_text("only copy\n")
    build("two")
    assert work.read_text() == "only copy\n"


# ---------------------------------------------------------------------------
# A rollback that cannot be safe is refused
# ---------------------------------------------------------------------------

OPEN_MERGE = "git merge --no-ff story/36-2-two > /dev/null\necho staged > base.txt\ngit add base.txt"


def test_rollback_is_refused_when_the_open_merge_cannot_be_saved(repo, tmp_path) -> None:
    git(repo, "branch", "recovery/epic-36/uncommitted")  # blocks the refs below that name
    state, visited = run_workflow_part(
        tmp_path, repo, {**two_conflicting_stories(repo, tmp_path), "test_command": "true"}, OPEN_MERGE
    )
    assert state["rollback_ok"] is False and visited[-1] == "summary"
    assert (repo / "base.txt").read_text() == "staged\n"


def test_rollback_is_refused_when_the_resolution_cannot_be_saved(repo, tmp_path) -> None:
    git(repo, "branch", "recovery")
    state, visited = run_workflow_part(
        tmp_path, repo, {**two_conflicting_stories(repo, tmp_path), "test_command": "false"}, RESOLVE
    )
    assert state["rollback_ok"] is False and visited[-1] == "summary"
    assert "refs de recuperação incompletas" in state["rollback_note"]
    assert git(repo, "rev-parse", "HEAD") != state["post_merge_head"]


@pytest.mark.parametrize("case", ["snapshot", "abort", "no head"])
def test_rollback_is_refused_when_a_step_fails(repo, tmp_path, monkeypatch, case) -> None:
    import the_edge_agent.bmad_epic_waves_git as git_module

    state = two_conflicting_stories(repo, tmp_path)
    state |= {"repo_path": str(repo), "epic_key": "epic-36", "test_command": "true"}
    state |= run_node("bmad-epic-waves", "merge_worktrees", state)
    assert state["pending_resolution"]
    subprocess.run(["sh", "-c", OPEN_MERGE], cwd=repo, check=False)
    real = subprocess.run

    def fail_abort(command, *args, **kwargs):
        if command == ["git", "merge", "--abort"]:
            return subprocess.CompletedProcess(command, 1, stdout="", stderr="abort failed")
        return real(command, *args, **kwargs)

    def no_snapshot(*args):
        raise RuntimeError("no space")

    with monkeypatch.context() as patch:
        if case == "snapshot":
            patch.setattr(git_module, "snapshot_uncommitted", no_snapshot)
        elif case == "abort":
            patch.setattr(subprocess, "run", fail_abort)
        else:
            state["post_merge_head"] = ""
        result = run_node("bmad-epic-waves", "verify_resolution", {**state, "resolution_output": ""})
    assert result["rollback_ok"] is False
    if case != "no head":
        assert (repo / "base.txt").read_text() == "staged\n"


@pytest.mark.parametrize("command", ["git merge --squash story/36-2-two", "git cherry-pick story/36-2-two"])
def test_conflict_without_an_open_merge_is_not_a_finished_rollback(repo, tmp_path, command) -> None:
    state, visited = run_workflow_part(
        tmp_path, repo, {**two_conflicting_stories(repo, tmp_path), "test_command": "true"},
        f"{command} > /dev/null 2>&1",
    )
    assert state["rollback_ok"] is False and visited[-1] == "summary"
    assert "shared.py" in state["rollback_note"] and "git restore" in state["rollback_note"]


def test_story_that_never_started_is_not_a_failure(repo, tmp_path, capsys) -> None:
    keys = ["36-1-a", "36-2-b"]
    state = {
        "repo_path": str(repo),
        "worktrees": [{"key": k, "branch": f"story/{k}", "path": str(tmp_path / k)} for k in keys],
        "run_waves_results": {"rc": 1, "succeeded": [], "failed": keys[:1]},
    }
    state |= run_node("bmad-epic-waves", "merge_worktrees", state)
    assert {k: v["kind"] for k, v in state["unmerged_reasons"].items()} == {
        keys[0]: "failed", keys[1]: "not_started"}
    assert state["merge_conflicts"] == keys
    capsys.readouterr()
    run_node("bmad-epic-waves", "summary", state)
    assert "Stories que não começaram:\n  36-2-b" in capsys.readouterr().out
