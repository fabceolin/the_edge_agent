"""Safety nets ported from bmad-epic-waves.js into the tea YAML workflows.

Every test here covers a mechanism that exists because of a real incident: two runs
racing on the same working tree, a merge conflict auto-resolved when it should not have
been, a story dispatched against a cross-epic dependency that was never satisfied, and a
green suite that never collected the code it was supposed to prove.
"""

from __future__ import annotations

import subprocess
import sys
import textwrap
from pathlib import Path

import pytest
import yaml

from the_edge_agent.bmad_epic_waves_git import (
    acquire_main_repo_lock,
    classify_conflict,
    heartbeat_main_repo_lock,
    release_main_repo_lock,
    suite_covers_paths,
)

ROOT = Path(__file__).parents[2]
WORKFLOWS = ROOT / "examples/workflows"


def git(repo: Path, *args: str) -> str:
    return subprocess.run(
        ["git", *args], cwd=repo, capture_output=True, text=True, check=True
    ).stdout.strip()


def init_repo(path: Path) -> Path:
    path.mkdir(parents=True, exist_ok=True)
    git(path, "init", "-b", "main")
    git(path, "config", "user.name", "Test")
    git(path, "config", "user.email", "test@example.com")
    (path / "base.txt").write_text("base\n")
    git(path, "add", "base.txt")
    git(path, "commit", "-m", "base")
    return path


def run_node(workflow: str, name: str, state: dict):
    spec = yaml.safe_load((WORKFLOWS / f"{workflow}.yaml").read_text())
    code = next(node["run"] for node in spec["nodes"] if node["name"] == name)
    namespace: dict = {}
    exec("def node(state):\n" + textwrap.indent(code, "    "), namespace)
    return namespace["node"](state)


def capture_run_waves_command(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, extra_state: dict
) -> tuple[list[str], dict]:
    dot_path = tmp_path / "waves.dot"
    dot_path.write_text("digraph waves { story [shape=box command=\"true\"]; }\n")
    calls: list[list[str]] = []

    def fake_run(command, **kwargs):
        calls.append(command)
        return subprocess.CompletedProcess(
            command, 0, stdout="", stderr="Completed: story\nNodes: 1/1 succeeded\n"
        )

    monkeypatch.setattr(subprocess, "run", fake_run)
    state = {
        "dot_path": str(dot_path),
        "tea_bin": "tea",
        "repo_path": str(tmp_path),
        **extra_state,
    }
    result = run_node("bmad-epic-waves", "run_waves", state)
    return calls[0], result["run_waves_results"]


@pytest.mark.parametrize(
    ("policy", "expects_continue_flag"),
    [(None, True), (False, True), (True, False)],
)
def test_run_waves_failure_policy(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, policy: bool | None, expects_continue_flag: bool
) -> None:
    extra = {} if policy is None else {"stop_on_wave_failure": policy}

    command, result = capture_run_waves_command(tmp_path, monkeypatch, extra)

    assert result["all_ok"] is True
    assert ("--dot-dependency-safe-continue" in command) is expects_continue_flag
    assert "--no-dot-stop-on-failure" not in command


@pytest.mark.parametrize(
    ("in_flight", "schedule"),
    [(None, "ready"), (True, "ready"), (False, "waves")],
)
def test_run_waves_schedule_follows_merge_mode(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    in_flight: bool | None,
    schedule: str,
) -> None:
    extra = {} if in_flight is None else {"integrate_in_flight": in_flight}

    command, _ = capture_run_waves_command(tmp_path, monkeypatch, extra)

    assert command[command.index("--dot-schedule") + 1] == schedule
    assert ("integrate_in_flight=false" in capsys.readouterr().out) is (in_flight is False)


@pytest.mark.parametrize(
    "stderr",
    [
        "Failed: A\nNodes: 1/1 succeeded\n",
        "Dependency-blocked: B [id=s1] (unsafe predecessors: A=failed)\n"
        "Nodes: 1/1 succeeded\n",
        "Failed: A (Timeout)\n"
        "Dependency-blocked: B [id=s1] (unsafe predecessors: A=failed)\n"
        "Nodes: 1/1 succeeded\n",
    ],
)
def test_run_waves_all_ok_rejects_inconsistent_failure_or_blocked_output(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    stderr: str,
) -> None:
    dot_path = tmp_path / "waves.dot"
    dot_path.write_text('digraph waves { story [shape=box command="true"]; }\n')
    monkeypatch.setattr(
        subprocess,
        "run",
        lambda command, **kwargs: subprocess.CompletedProcess(
            command, 0, stdout="Completed: story\n", stderr=stderr
        ),
    )

    result = run_node(
        "bmad-epic-waves",
        "run_waves",
        {
            "dot_path": str(dot_path),
            "tea_bin": "tea",
            "repo_path": str(tmp_path),
            "stop_on_wave_failure": False,
        },
    )["run_waves_results"]

    assert result["all_ok"] is False


def test_dependency_blocked_story_is_never_promoted_as_an_independent_retry(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    dot_path = tmp_path / "waves.dot"
    dot_path.write_text("digraph waves {}\n")
    commands: list[list[str]] = []

    def fake_run(command, **kwargs):
        commands.append(command)
        if command[:2] == ["git", "rev-parse"]:
            return subprocess.CompletedProcess(command, 0, stdout="a" * 40, stderr="")
        if isinstance(command, list) and "--from-dot" in command:
            invoked_dot = Path(command[command.index("--from-dot") + 1])
            if invoked_dot == dot_path:
                return subprocess.CompletedProcess(
                    command,
                    1,
                    stdout="",
                    stderr=(
                        "Completed: C\n"
                        "Failed: A\n"
                        "Dependency-blocked: B [id=s1] (unsafe predecessors: A=failed)\n"
                        "Nodes: 1/2 succeeded, 1 skipped\n"
                    ),
                )
            return subprocess.CompletedProcess(
                command, 0, stdout="", stderr="Completed: A\nNodes: 1/1 succeeded\n"
            )
        return subprocess.CompletedProcess(command, 0, stdout="", stderr="")

    monkeypatch.setattr(subprocess, "run", fake_run)
    monkeypatch.setattr(
        "the_edge_agent.bmad_epic_waves_git.snapshot_uncommitted", lambda *_args: "a" * 40
    )
    wave_state = {
        "dot_path": str(dot_path),
        "tea_bin": "tea",
        "repo_path": str(tmp_path),
        "stop_on_wave_failure": False,
    }
    wave_result = run_node("bmad-epic-waves", "run_waves", wave_state)
    parsed = wave_result["run_waves_results"]

    assert parsed["rc"] == 1
    assert parsed["failed"] == ["A"]
    assert parsed["dependency_blocked"] == ["B"]
    assert parsed["dependency_blocked_ids"] == ["s1"]

    worktrees = []
    for key in ("A", "B", "C"):
        path = tmp_path / key
        path.mkdir()
        worktrees.append({"key": key, "path": str(path), "branch": f"story/{key}"})
    escalation = run_node(
        "bmad-epic-waves",
        "escalate_failed",
        {
            "run_waves_results": parsed,
            "worktrees": worktrees,
            "story_routes": {"A": "small", "B": "small", "C": "small"},
            "dot_payloads": {key: {"story": key} for key in ("A", "B", "C")},
            "tier_providers": {"standard": "codex"},
            "fix_tier_providers": {"standard": "codex_frontier"},
            "auto_model": True,
            "repo_path": str(tmp_path),
            "target_branch": "main",
            "tea_bin": "tea",
            "subgraph_path": "story.yaml",
            "epic_key": "epic-test",
        },
    )

    assert [item["key"] for item in escalation["escalations"]] == ["A"]
    assert escalation["run_waves_results"]["rc"] == 1
    assert escalation["run_waves_results"]["all_ok"] is False
    escalation_call = [
        command
        for command in commands
        if isinstance(command, list)
        and "--from-dot" in command
        and Path(command[command.index("--from-dot") + 1]) != dot_path
    ][0]
    escalation_dot = Path(escalation_call[escalation_call.index("--from-dot") + 1])
    assert 'label="A"' in escalation_dot.read_text()
    assert 'label="B"' not in escalation_dot.read_text()


def test_discover_preserves_an_explicit_caller_test_command(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    (tmp_path / "Makefile").write_text("test:\n\tpytest -q\n")
    monkeypatch.chdir(tmp_path)

    result = run_node(
        "bmad-epic-waves",
        "discover_epic",
        {
            "arg": "epic-78",
            "repo_path": str(tmp_path),
            "test_command": "python /tmp/baseline_gate.py check",
        },
    )

    assert result["test_command"] == "python /tmp/baseline_gate.py check"


def conflicting_repo(
    tmp_path: Path, ours: str, theirs: str, filename: str = "shared.py"
) -> Path:
    """Leave `repo` sitting on an unresolved merge conflict in `filename`."""
    repo = init_repo(tmp_path / "repo")
    (repo / filename).write_text("a\nb\nc\n")
    git(repo, "add", filename)
    git(repo, "commit", "-m", "shared base")

    git(repo, "checkout", "-b", "story/one")
    (repo / filename).write_text(ours)
    git(repo, "commit", "-am", "one")

    git(repo, "checkout", "main")
    git(repo, "checkout", "-b", "story/two")
    (repo / filename).write_text(theirs)
    git(repo, "commit", "-am", "two")

    git(repo, "checkout", "main")
    git(repo, "merge", "--no-ff", "-m", "m1", "story/one")
    subprocess.run(
        ["git", "merge", "--no-ff", "-m", "m2", "story/two"],
        cwd=repo,
        capture_output=True,
        text=True,
        check=False,
    )
    return repo


# ---------------------------------------------------------------------------
# CROSS-RUN LOCK
# ---------------------------------------------------------------------------


def _spawn_holder(repo: Path, token: str) -> subprocess.Popen:
    """A holder in ANOTHER process — the only shape that really tests the queue."""
    script = textwrap.dedent(
        f"""
        import time
        from the_edge_agent.bmad_epic_waves_git import acquire_main_repo_lock
        r = acquire_main_repo_lock({str(repo)!r}, {token!r})
        print("held" if r["acquired"] else "failed", flush=True)
        time.sleep(60)
        """
    )
    proc = subprocess.Popen(
        [sys.executable, "-c", script], stdout=subprocess.PIPE, text=True
    )
    assert proc.stdout.readline().strip() == "held"
    return proc


def test_second_run_cannot_take_a_held_lock(tmp_path: Path) -> None:
    holder = _spawn_holder(tmp_path, "sibling-run")
    try:
        second = acquire_main_repo_lock(tmp_path, wait_seconds=0.3, poll_seconds=0.05)

        assert second["acquired"] is False
        assert second["reason"] == "lock_timeout"
    finally:
        holder.kill()
        holder.wait(timeout=10)


def test_a_second_token_in_the_same_process_is_refused_not_granted(
    tmp_path: Path,
) -> None:
    """flock is re-entrant per process; handing out a second owner would mean the
    first release drops the lock under the second one's feet."""
    first = acquire_main_repo_lock(tmp_path, "prep")
    assert first["acquired"] is True

    second = acquire_main_repo_lock(tmp_path, "integrate", wait_seconds=0)

    assert second["acquired"] is False
    assert second["reason"] == "already_held_here"
    assert release_main_repo_lock(tmp_path, "prep") is True


def test_release_refuses_a_token_that_is_not_the_holder(tmp_path: Path) -> None:
    mine = acquire_main_repo_lock(tmp_path)
    try:
        assert release_main_repo_lock(tmp_path, "someone-else") is False
        assert heartbeat_main_repo_lock(tmp_path, mine["owner"]) is True
    finally:
        assert release_main_repo_lock(tmp_path, mine["owner"]) is True


def test_a_live_holder_is_never_displaced_however_long_it_holds(tmp_path: Path) -> None:
    """No staleness window to age out of: the lock lasts exactly as long as the
    process, so a slow-but-alive holder cannot lose it to a waiter."""
    holder = _spawn_holder(tmp_path, "slow-suite")
    try:
        waiter = acquire_main_repo_lock(tmp_path, wait_seconds=0.3, poll_seconds=0.05)

        assert waiter["acquired"] is False
        assert waiter["reason"] == "lock_timeout"
    finally:
        holder.kill()
        holder.wait(timeout=10)


def test_a_dead_holder_frees_the_queue_immediately(tmp_path: Path) -> None:
    """What the old steal protocol existed for: run_waves kills the whole tmux
    session on timeout, and a story process dying mid-merge used to leave a lock
    standing until someone judged it stale."""
    holder = _spawn_holder(tmp_path, "doomed")
    holder.kill()
    holder.wait(timeout=10)

    taken = acquire_main_repo_lock(tmp_path, wait_seconds=5, poll_seconds=0.05)

    assert taken["acquired"] is True
    assert release_main_repo_lock(tmp_path, taken["owner"]) is True


def test_orphan_stash_blocks_the_lock_before_anything_merges(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")
    (repo / "base.txt").write_text("work nobody claimed\n")
    git(repo, "stash", "push", "-m", "orphan")

    blocked = acquire_main_repo_lock(repo, wait_seconds=0)

    assert blocked["acquired"] is False
    assert blocked["reason"] == "orphan_stash"
    assert acquire_main_repo_lock(repo, wait_seconds=0, check_stash=False)["acquired"]


def test_unusable_lock_path_is_reported_as_environment_not_as_held(
    tmp_path: Path,
) -> None:
    # A file where the .claude directory should be: mkdir cannot work here, and that must
    # never be read as "a sibling holds the lock" (which would wedge every future run).
    (tmp_path / ".claude").write_text("not a directory\n")

    result = acquire_main_repo_lock(tmp_path, wait_seconds=0)

    assert result["acquired"] is False
    assert result["reason"] == "environment"


# ---------------------------------------------------------------------------
# MERGE CONFLICT ELIGIBILITY
# ---------------------------------------------------------------------------


def test_pure_add_add_conflict_is_eligible(tmp_path: Path) -> None:
    repo = conflicting_repo(
        tmp_path,
        ours="a\nb\nc\ndef alpha():\n    return 1\n",
        theirs="a\nb\nc\ndef beta():\n    return 2\n",
    )

    verdict = classify_conflict(repo, ["shared.py"], test_command="pytest")

    assert verdict["eligible"] is True
    assert verdict["reason"] == "pure_add_add"


def test_conflict_is_never_eligible_without_a_suite_to_gate_it(tmp_path: Path) -> None:
    repo = conflicting_repo(
        tmp_path,
        ours="a\nb\nc\ndef alpha():\n    return 1\n",
        theirs="a\nb\nc\ndef beta():\n    return 2\n",
    )

    verdict = classify_conflict(repo, ["shared.py"], test_command="   ")

    assert verdict["eligible"] is False
    assert verdict["reason"] == "no_test_command"


def test_side_that_modified_existing_lines_is_not_insertion_only(
    tmp_path: Path,
) -> None:
    repo = conflicting_repo(
        tmp_path,
        ours="a\nB-CHANGED\nc\ndef alpha():\n    return 1\n",
        theirs="a\nb\nc\ndef beta():\n    return 2\n",
    )

    verdict = classify_conflict(repo, ["shared.py"], test_command="pytest")

    assert verdict["eligible"] is False
    assert "not_insertion_only" in verdict["reason"]


def test_both_sides_adding_the_same_identity_is_a_semantic_collision(
    tmp_path: Path,
) -> None:
    # Textually mergeable, semantically not: both stories register the same route.
    repo = conflicting_repo(
        tmp_path,
        ours='a\nb\nc\npath("relatorios/", relatorios_view, name="relatorios")\n',
        theirs='a\nb\nc\npath("relatorios/", outra_view, name="relatorios_v2")\n',
    )

    verdict = classify_conflict(repo, ["shared.py"], test_command="pytest")

    assert verdict["eligible"] is False
    assert "shared_identities" in verdict["reason"]


def test_add_add_of_a_brand_new_path_has_no_ancestor_and_is_never_eligible(
    tmp_path: Path,
) -> None:
    repo = init_repo(tmp_path / "repo")
    git(repo, "checkout", "-b", "story/one")
    (repo / "0002_thing.py").write_text("migration one\n")
    git(repo, "add", "0002_thing.py")
    git(repo, "commit", "-m", "one")
    git(repo, "checkout", "main")
    git(repo, "checkout", "-b", "story/two")
    (repo / "0002_thing.py").write_text("migration two\n")
    git(repo, "add", "0002_thing.py")
    git(repo, "commit", "-m", "two")
    git(repo, "checkout", "main")
    git(repo, "merge", "--no-ff", "-m", "m1", "story/one")
    subprocess.run(
        ["git", "merge", "--no-ff", "-m", "m2", "story/two"],
        cwd=repo,
        capture_output=True,
        text=True,
        check=False,
    )

    verdict = classify_conflict(repo, ["0002_thing.py"], test_command="pytest")

    assert verdict["eligible"] is False
    assert "add_add_without_ancestor" in verdict["reason"]


def test_sprint_status_is_never_auto_reconciled(tmp_path: Path) -> None:
    repo = conflicting_repo(
        tmp_path,
        ours="a\nb\nc\nalpha: done\n",
        theirs="a\nb\nc\nbeta: done\n",
        filename="shared.py",
    )

    verdict = classify_conflict(
        repo, ["shared.py"], test_command="pytest", protected_paths=["shared.py"]
    )

    assert verdict["eligible"] is False
    assert "protected_path" in verdict["reason"]


@pytest.mark.parametrize(
    "path", ["poetry.lock", "package-lock.json", "node_modules/x.js"]
)
def test_generated_and_lock_files_are_never_eligible(tmp_path: Path, path: str) -> None:
    repo = init_repo(tmp_path / "repo")

    verdict = classify_conflict(repo, [path], test_command="pytest")

    assert verdict["eligible"] is False
    assert "generated_or_lock_file" in verdict["reason"]


# ---------------------------------------------------------------------------
# SUITE COVERAGE
# ---------------------------------------------------------------------------


def test_tests_delivered_outside_the_declared_scope_make_green_meaningless(
    tmp_path: Path,
) -> None:
    repo = tmp_path / "repo"
    repo.mkdir()
    (repo / "pyproject.toml").write_text(
        '[tool.pytest.ini_options]\ntestpaths = ["python/tests"]\n'
    )

    assert (
        suite_covers_paths(repo, ["apps/billing/tests/test_new.py"])["covers"] is False
    )
    assert suite_covers_paths(repo, ["python/tests/test_new.py"])["covers"] is True


def test_a_repo_without_declared_scope_is_unknown_not_false(tmp_path: Path) -> None:
    repo = tmp_path / "repo"
    repo.mkdir()

    assert suite_covers_paths(repo, ["anywhere/tests/test_x.py"])["covers"] is None


# ---------------------------------------------------------------------------
# GRAPH — cross-epic blockers and complexity tiers (build_waves, dry run)
# ---------------------------------------------------------------------------


def graph_state(repo: Path, graph_output: str, **overrides) -> dict:
    candidates = [
        {"key": "36-1-base", "title": "base", "status": "backlog", "epic_num": "36"},
        {
            "key": "36-2-consumidora",
            "title": "consome a base",
            "status": "backlog",
            "epic_num": "36",
        },
        {
            "key": "36-3-solta",
            "title": "independente",
            "status": "backlog",
            "epic_num": "36",
        },
    ]
    state = {
        "repo_path": str(repo),
        "epic_key": "epic-36",
        "epic_num": "36",
        "candidates": candidates,
        "stories": candidates,
        "sprint_status_path": "_bmad-output/implementation-artifacts/sprint-status.yaml",
        "implementation_artifacts_dir": "_bmad-output/implementation-artifacts",
        "target_branch": "main",
        "test_command": "pytest",
        "dry_run": True,
        "graph_output": {"content": graph_output},
    }
    state.update(overrides)
    return state


def test_omitted_dev_model_resolves_for_every_epic_wave_llm_call() -> None:
    from jinja2 import Template

    spec = yaml.safe_load((WORKFLOWS / "bmad-epic-waves.yaml").read_text())
    expected = (
        "{{ state.dev_model or ('claude-opus-5' if (state.dev_harness_family or state.dev_harness or '').lower().startswith('claude') "
        "else ('gpt-5.6-sol' if (state.dev_harness_family or state.dev_harness or '').lower().startswith('codex') else 'gemini-4-neon-xhigh')) }}"
    )
    llm_models = [
        node["with"]["model"]
        for node in spec["nodes"]
        if node.get("uses") == "llm.call"
    ]
    llm_commands = [
        node["with"].get("shell_command")
        for node in spec["nodes"]
        if node.get("uses") == "llm.call"
    ]

    assert llm_models
    assert set(llm_models) == {expected}
    assert set(llm_commands) == {"{{ state.dev_harness_command | default('', true) }}"}
    prep = next(node for node in spec["nodes"] if node["name"] == "prep_create")
    assert prep["input"]["dev_model"] == expected
    assert prep["input"]["dev_harness"] == "{{ state.dev_harness | default('agy', true) }}"
    assert prep["input"]["dev_harness_command"] == "{{ state.dev_harness_command | default('', true) }}"

    # Verify Jinja resolution for default (agy), claude, wrappers (claude-b), custom family:cmd, codex, and explicit override.
    tpl = Template(expected)
    assert tpl.render(state={}) == "gemini-4-neon-xhigh"
    assert tpl.render(state={"dev_harness": "agy"}) == "gemini-4-neon-xhigh"
    assert tpl.render(state={"dev_harness": "claude"}) == "claude-opus-5"
    assert tpl.render(state={"dev_harness": "claude-b"}) == "claude-opus-5"
    assert tpl.render(state={"dev_harness": "claude:/opt/bin/acct-b"}) == "claude-opus-5"
    assert tpl.render(state={"dev_harness": "/opt/bin/custom", "dev_harness_family": "claude"}) == "claude-opus-5"
    assert tpl.render(state={"dev_harness": "codex"}) == "gpt-5.6-sol"
    assert tpl.render(state={"dev_harness": "codex-work"}) == "gpt-5.6-sol"
    assert tpl.render(state={"dev_harness": "agy", "dev_model": "gemini-4-neon-high"}) == "gemini-4-neon-high"


def test_review_harness_exposes_agy_default_plus_claude_and_codex_providers() -> None:
    from jinja2 import Template

    epic = yaml.safe_load((WORKFLOWS / "bmad-epic-waves.yaml").read_text())
    cycle = yaml.safe_load((WORKFLOWS / "bmad-story-cycle.yaml").read_text())
    create = yaml.safe_load((WORKFLOWS / "bmad-create-story.yaml").read_text())

    assert epic["state_schema"]["review_harness"] == "str"
    assert epic["settings"]["shell_providers"]["agy"]["command"] == "agy"
    assert create["settings"]["shell_providers"]["agy"]["command"] == "agy"
    assert cycle["settings"]["shell_providers"]["agy_review"]["command"] == "agy"
    assert cycle["settings"]["shell_providers"]["claude_review"]["command"] == "claude"
    assert cycle["settings"]["shell_providers"]["codex_review"]["command"] == "codex"
    assert "--model" in cycle["settings"]["shell_providers"]["agy_review"]["args"]
    assert "--dangerously-skip-permissions" in cycle["settings"]["shell_providers"]["agy_review"]["args"]
    assert "--input-format" in cycle["settings"]["shell_providers"]["agy_review"]["args"]
    assert "--effort" not in cycle["settings"]["shell_providers"]["agy_review"]["args"]
    assert "--model" in cycle["settings"]["shell_providers"]["claude_review"]["args"]

    review = next(node for node in cycle["nodes"] if node["name"] == "code_review")
    provider_tpl = Template(review["with"]["shell_provider"])
    model_tpl = Template(review["with"]["model"])
    assert provider_tpl.render(state={}) == "agy_review"
    assert model_tpl.render(state={}) == "claude-opus-5-5-high"
    assert provider_tpl.render(state={"review_harness": "claude"}) == "claude_review"
    assert model_tpl.render(state={"review_harness": "claude"}) == "claude-opus-5"
    assert provider_tpl.render(state={"review_harness": "codex"}) == "codex_review"
    assert model_tpl.render(state={"review_harness": "codex"}) == "gpt-5.6-sol"
    assert model_tpl.render(state={"review_harness": "agy", "review_model": "gemini-4-neon-xhigh"}) == "gemini-4-neon-xhigh"


def test_graph_prompt_respects_literal_order_and_later_go_live_gates() -> None:
    spec = yaml.safe_load((WORKFLOWS / "bmad-epic-waves.yaml").read_text())
    graph = next(node for node in spec["nodes"] if node["name"] == "graph_llm")
    prompt = graph["with"]["messages"][0]["content"]

    assert "ordem literal de dependência ou serialização vence" in prompt
    assert "nunca crie a aresta de arquivo oposta" in prompt
    assert "evidência de go-live NÃO é dependência dura" in prompt
    assert "não emita `EXTERNAL_BLOCKER`" in prompt


def test_graph_provider_error_fails_closed_instead_of_building_zero_edges(
    tmp_path: Path,
) -> None:
    repo = init_repo(tmp_path / "repo")
    state = graph_state(repo, "")
    state["graph_output"] = {
        "error": "Shell provider 'codex' requires a model parameter",
        "success": False,
    }

    with pytest.raises(RuntimeError, match="refusing to build an all-parallel plan"):
        run_node("bmad-epic-waves", "build_waves", state)


def test_empty_graph_provider_content_fails_closed(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")

    with pytest.raises(RuntimeError, match="returned empty content"):
        run_node("bmad-epic-waves", "build_waves", graph_state(repo, ""))


def test_cross_epic_blocker_skips_the_story_and_everything_downstream(
    tmp_path: Path,
) -> None:
    repo = init_repo(tmp_path / "repo")
    output = (
        "EDGE: 36-1-base -> 36-2-consumidora [logic] EVIDENCE: consome o contrato\n"
        "EXTERNAL_BLOCKER: 36-1-base NEEDS 35-3-gate-do-tema STATUS in-progress "
        "EVIDENCE: Task 0 exige o gate do epic-35\n"
    )

    result = run_node("bmad-epic-waves", "build_waves", graph_state(repo, output))

    # A dependente cai junto: despachá-la produziria código contra um contrato inexistente.
    assert result["blocked_stories"] == ["36-1-base", "36-2-consumidora"]
    assert result["waves"] == [["36-3-solta"]]
    assert result["external_blockers"][0]["requires_key"] == "35-3-gate-do-tema"


def test_satisfied_cross_epic_dependency_does_not_block(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")
    output = (
        "EXTERNAL_BLOCKER: 36-1-base NEEDS 35-3-gate-do-tema STATUS done "
        "EVIDENCE: Task 0 exige o gate do epic-35\n"
    )

    result = run_node("bmad-epic-waves", "build_waves", graph_state(repo, output))

    assert result["blocked_stories"] == []


def test_blocker_naming_an_unresolvable_story_is_ignored_not_silently_applied(
    tmp_path: Path,
) -> None:
    repo = init_repo(tmp_path / "repo")
    output = "EXTERNAL_BLOCKER: 99-nao-existe NEEDS 35-3-gate STATUS backlog EVIDENCE: ruído\n"

    result = run_node("bmad-epic-waves", "build_waves", graph_state(repo, output))

    assert result["blocked_stories"] == []
    assert result["external_blockers"] == []


def test_complexity_maps_each_story_to_its_tier_provider(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")
    output = (
        "COMPLEXITY: 36-1-base [standard] contrato novo consumido por outra story\n"
        "RISK_FLAGS: 36-1-base [none] sem risco adicional\n"
        "COMPLEXITY: 36-3-solta [trivial] troca de constante\n"
        "RISK_FLAGS: 36-3-solta [none] sem risco adicional\n"
    )

    result = run_node(
        "bmad-epic-waves", "build_waves", graph_state(repo, output, auto_model=True)
    )

    assert result["story_tiers"] == {"36-1-base": "standard", "36-3-solta": "trivial"}
    assert result["story_routes"] == {"36-1-base": "standard", "36-3-solta": "trivial"}
    assert result["tier_providers"]["trivial"] == "agy_trivial"
    assert result["dot_payloads"]["36-1-base"]["dev_provider"] == "agy_standard"
    assert result["dot_payloads"]["36-1-base"]["fix_provider"] == "agy_high_risk"
    assert result["dot_payloads"]["36-1-base"]["review_provider"] == "agy_review"
    assert result["dot_payloads"]["36-1-base"]["review_model"] == "claude-opus-5-5-high"
    assert result["dot_payloads"]["36-1-base"]["finish_provider"] == "agy_finish"
    # A story que o classificador omitiu cai no default, e isso não é erro.
    assert "36-2-consumidora" not in result["story_tiers"]
    assert result["dot_payloads"]["36-2-consumidora"]["dev_provider"] == "agy"
    assert result["dot_payloads"]["36-2-consumidora"]["fix_provider"] == "agy_frontier"


@pytest.mark.parametrize(
    ("harness", "expected_standard", "expected_fix", "expected_fallback", "expected_finish"),
    [
        ("agy", "agy_standard", "agy_high_risk", "agy", "agy_finish"),
        ("claude", "claude_standard", "claude_high_risk", "claude", "claude_finish"),
        ("codex", "codex_standard", "codex_high_risk", "codex", "codex_finish"),
    ],
)
def test_explicit_dev_harness_maps_all_tier_and_fallback_providers(
    tmp_path: Path,
    harness: str,
    expected_standard: str,
    expected_fix: str,
    expected_fallback: str,
    expected_finish: str,
) -> None:
    repo = init_repo(tmp_path / "repo")
    output = (
        "COMPLEXITY: 36-1-base [standard] contrato novo\n"
        "RISK_FLAGS: 36-1-base [none] sem risco\n"
    )
    result = run_node(
        "bmad-epic-waves",
        "build_waves",
        graph_state(repo, output, auto_model=True, dev_harness=harness),
    )
    assert result["dot_payloads"]["36-1-base"]["dev_provider"] == expected_standard
    assert result["dot_payloads"]["36-1-base"]["fix_provider"] == expected_fix
    assert result["dot_payloads"]["36-1-base"]["finish_provider"] == expected_finish
    assert result["dot_payloads"]["36-2-consumidora"]["dev_provider"] == expected_fallback


def test_complexity_accepts_valid_bare_tier_from_shell_provider(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")
    output = (
        "COMPLEXITY: 36-1-base frontier contrato transversal\n"
        "RISK_FLAGS: 36-1-base [none] sem risco adicional\n"
    )

    result = run_node(
        "bmad-epic-waves", "build_waves", graph_state(repo, output, auto_model=True)
    )

    assert result["story_tiers"] == {"36-1-base": "frontier"}
    assert result["story_routes"] == {"36-1-base": "frontier"}
    assert result["dot_payloads"]["36-1-base"]["dev_provider"] == "agy_frontier"


def test_complexity_is_ignored_when_auto_model_is_off(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")
    output = "COMPLEXITY: 36-1-base [trivial] qualquer coisa\n"

    result = run_node(
        "bmad-epic-waves",
        "build_waves",
        graph_state(repo, output, auto_model=False),
    )

    assert result["story_tiers"] == {}
    assert result["story_routes"] == {}


def test_explicit_dependencies_bypass_classification_and_keep_conservative_fallback(
    tmp_path: Path,
) -> None:
    repo = init_repo(tmp_path / "repo")
    result = run_node(
        "bmad-epic-waves",
        "build_waves",
        graph_state(
            repo,
            "COMPLEXITY: 36-1-base [trivial] deve ser ignorada\n",
            deps={"36-2-consumidora": ["36-1-base"]},
        ),
    )

    assert result["story_tiers"] == {}
    assert result["story_routes"] == {}
    assert all(
        payload["dev_provider"] == "agy"
        for payload in result["dot_payloads"].values()
    )


def test_balanced_routing_is_default_and_risk_flags_only_raise_routes(
    tmp_path: Path,
) -> None:
    repo = init_repo(tmp_path / "repo")
    output = (
        "COMPLEXITY: 36-1-base [trivial] edição curta\n"
        "RISK_FLAGS: 36-1-base [public_contract] muda contrato público\n"
        "COMPLEXITY: 36-2-consumidora [small] mudança localizada\n"
        "RISK_FLAGS: 36-2-consumidora [large_context] repo muito grande\n"
        "COMPLEXITY: 36-3-solta [standard] fluxo convencional\n"
        "RISK_FLAGS: 36-3-solta [schema_or_migration] altera schema\n"
    )

    # auto_model omitido: a política balanceada é o novo default.
    result = run_node("bmad-epic-waves", "build_waves", graph_state(repo, output))

    assert result["story_routes"] == {
        "36-1-base": "high_risk",
        "36-2-consumidora": "transversal",
        "36-3-solta": "frontier",
    }
    assert result["story_risk_flags"]["36-1-base"] == ["public_contract"]
    assert result["dot_payloads"]["36-1-base"]["dev_provider"] == "agy_high_risk"
    assert result["dot_payloads"]["36-2-consumidora"]["dev_provider"] == "agy_transversal"
    assert result["dot_payloads"]["36-3-solta"]["dev_provider"] == "agy_frontier"


def test_unknown_risk_flag_fails_safe_to_frontier(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")
    output = (
        "COMPLEXITY: 36-1-base [trivial] edição curta\n"
        "RISK_FLAGS: 36-1-base [quantum_contract] flag fora do contrato\n"
    )

    result = run_node("bmad-epic-waves", "build_waves", graph_state(repo, output))

    assert result["story_routes"]["36-1-base"] == "frontier"
    assert result["story_risk_flags"]["36-1-base"] == ["unknown:quantum_contract"]
    assert result["dot_payloads"]["36-1-base"]["dev_provider"] == "agy_frontier"


def test_missing_or_malformed_risk_line_fails_safe_to_frontier(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")
    output = (
        "COMPLEXITY: 36-1-base [trivial] edição curta\n"
        "RISK_FLAGS: 36-1-base sem-colchetes\n"
    )

    result = run_node("bmad-epic-waves", "build_waves", graph_state(repo, output))

    assert result["story_routes"]["36-1-base"] == "frontier"
    assert result["story_risk_flags"]["36-1-base"] == ["missing:risk_flags"]


def test_story_cycle_providers_match_the_balanced_policy() -> None:
    spec = yaml.safe_load((WORKFLOWS / "bmad-story-cycle.yaml").read_text())
    providers = spec["settings"]["shell_providers"]

    def args(name: str) -> list[str]:
        return providers[name]["args"]

    # AGY balanced Gemini 4 + Claude Opus 5.5 review policy
    assert "gemini-4-hydrogen-low" in args("agy_trivial")
    assert "gemini-4-hydrogen-medium" in args("agy_small")
    assert "gemini-4-carbon-medium" in args("agy_standard")
    assert "gemini-4-carbon-high" in args("agy_transversal")
    assert "gemini-4-neon-high" in args("agy_high_risk")
    assert "gemini-4-neon-xhigh" in args("agy_frontier")
    assert "gemini-4-hydrogen-low" in args("agy_finish")
    assert "{model}" in args("agy")
    assert "{model}" in args("agy_review")
    for agy_name in (
        "agy",
        "agy_review",
        "agy_trivial",
        "agy_small",
        "agy_standard",
        "agy_transversal",
        "agy_high_risk",
        "agy_frontier",
        "agy_finish",
    ):
        assert providers[agy_name]["command"] == "agy"
        assert providers[agy_name]["stdin_mode"] == "pipe"
        assert "--dangerously-skip-permissions" in args(agy_name)
        assert "--disable-slash-commands" in args(agy_name)
        assert "--input-format" in args(agy_name)
        assert "text" in args(agy_name)
        assert "--effort" not in args(agy_name)

    # Codex policy preserved for explicit opt-in
    assert "model=gpt-5.6-luna" in args("codex_trivial")
    assert "model_reasoning_effort=low" in args("codex_trivial")
    assert "model=gpt-5.6-terra" in args("codex_small")
    assert "model_reasoning_effort=medium" in args("codex_small")
    assert "model=gpt-5.6-terra" in args("codex_standard")
    assert "model_reasoning_effort=high" in args("codex_standard")
    assert "model=gpt-5.6-terra" in args("codex_transversal")
    assert "model_reasoning_effort=xhigh" in args("codex_transversal")
    assert "model=gpt-5.6-sol" in args("codex_high_risk")
    assert "model_reasoning_effort=high" in args("codex_high_risk")
    assert "model=gpt-5.6-sol" in args("codex_frontier")
    assert "model_reasoning_effort=xhigh" in args("codex_frontier")
    assert "model={model}" in args("codex_review")
    assert "model_reasoning_effort=xhigh" in args("codex_review")
    assert "model=gpt-5.6-luna" in args("codex_finish")
    assert "model_reasoning_effort=low" in args("codex_finish")

    # Claude monotonic balanced policy: sonnet/low-medium -> opus/medium-xhigh;
    # default orchestrator/review effort is high (not max), with fable/max opt-in.
    def flag_value(name: str, flag: str) -> str:
        a = args(name)
        return a[a.index(flag) + 1]

    assert flag_value("claude", "--model") == "{model}"
    assert flag_value("claude", "--effort") == "high"
    assert flag_value("claude_review", "--model") == "{model}"
    assert flag_value("claude_review", "--effort") == "high"
    assert flag_value("claude_trivial", "--model") == "claude-sonnet-5"
    assert flag_value("claude_trivial", "--effort") == "low"
    assert flag_value("claude_small", "--model") == "claude-sonnet-5"
    assert flag_value("claude_small", "--effort") == "medium"
    assert flag_value("claude_standard", "--model") == "claude-opus-5"
    assert flag_value("claude_standard", "--effort") == "medium"
    assert flag_value("claude_transversal", "--model") == "claude-opus-5"
    assert flag_value("claude_transversal", "--effort") == "high"
    assert flag_value("claude_high_risk", "--model") == "claude-opus-5"
    assert flag_value("claude_high_risk", "--effort") == "high"
    assert flag_value("claude_frontier", "--model") == "claude-opus-5"
    assert flag_value("claude_frontier", "--effort") == "xhigh"
    assert flag_value("claude_finish", "--model") == "claude-sonnet-5"
    assert flag_value("claude_finish", "--effort") == "low"
    assert flag_value("claude_fable", "--model") == "claude-fable-5"
    assert flag_value("claude_fable", "--effort") == "xhigh"
    assert flag_value("claude_max", "--model") == "{model}"
    assert flag_value("claude_max", "--effort") == "max"

    for wf_name in ("bmad-epic-waves.yaml", "bmad-create-story.yaml"):
        wf = yaml.safe_load((WORKFLOWS / wf_name).read_text())
        wf_args = wf["settings"]["shell_providers"]["claude"]["args"]
        assert wf_args[wf_args.index("--effort") + 1] == "high"


def test_discover_epic_falls_back_to_dot_agent_skills_dir(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    (tmp_path / ".agent" / "skills").mkdir(parents=True)
    monkeypatch.chdir(tmp_path)

    result = run_node(
        "bmad-epic-waves",
        "discover_epic",
        {"arg": "epic-1", "repo_path": str(tmp_path)},
    )
    assert result["skills_dir"] == str(tmp_path / ".agent" / "skills")


def test_invalid_harnesses_are_refused(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")
    with pytest.raises(ValueError, match="dev_harness inválido"):
        run_node(
            "bmad-epic-waves",
            "build_waves",
            graph_state(repo, "ANALYSIS: ok", dev_harness="unknown"),
        )
    with pytest.raises(ValueError, match="review_harness inválido"):
        run_node(
            "bmad-epic-waves",
            "build_waves",
            graph_state(repo, "ANALYSIS: ok", review_harness="unknown"),
        )


def test_duplicate_complexity_entry_keeps_the_first_and_reports(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")
    output = (
        "COMPLEXITY: 36-1-base [trivial] primeira\n"
        "COMPLEXITY: 36-1-base [frontier] segunda\n"
    )

    result = run_node(
        "bmad-epic-waves", "build_waves", graph_state(repo, output, auto_model=True)
    )

    assert result["story_tiers"]["36-1-base"] == "trivial"


# ---------------------------------------------------------------------------
# STORY CYCLE — dev retry and verification-incomplete
# ---------------------------------------------------------------------------


def test_dev_that_died_without_a_report_is_retried_once() -> None:
    first = run_node("bmad-story-cycle", "parse_dev", {"dev_output": {"content": "  "}})
    assert first["_dev_next"] == "retry"
    assert first["dev_retried"] is True

    second = run_node(
        "bmad-story-cycle",
        "parse_dev",
        {"dev_output": {"content": "  "}, "dev_retried": True},
    )
    assert second["_dev_next"] == "review"


def test_a_dev_that_reported_a_halt_is_not_retried() -> None:
    halt = "HALT: falta a migration do epic-35, não dá para seguir sem ela nesta story."

    result = run_node(
        "bmad-story-cycle", "parse_dev", {"dev_output": {"content": halt}}
    )

    assert result["_dev_next"] == "review"


def test_verification_incomplete_is_read_from_the_explicit_marker_only() -> None:
    reported = run_node(
        "bmad-story-cycle",
        "parse_dev",
        {"dev_output": {"content": "DEV_DONE\nVERIFICATION_INCOMPLETE: true\n"}},
    )
    assert reported["verification_incomplete"] is True

    quoted = run_node(
        "bmad-story-cycle",
        "parse_dev",
        {
            "dev_output": {
                "content": "DEV_DONE\nrodei tudo; nada de VERIFICATION_INCOMPLETE aqui\n"
            }
        },
    )
    assert quoted["verification_incomplete"] is False


def test_dead_reviewer_is_retried_once_instead_of_counting_as_changes_requested() -> (
    None
):
    first = run_node(
        "bmad-story-cycle", "check_review_status", {"review_output": {"content": ""}}
    )
    assert first["review_status"] == "RETRY"

    second = run_node(
        "bmad-story-cycle",
        "check_review_status",
        {"review_output": {"content": ""}, "review_retried": True},
    )
    assert second["review_status"] == "CHANGES_REQUESTED"


def test_first_changes_requested_promotes_the_fix_provider() -> None:
    result = run_node(
        "bmad-story-cycle",
        "check_review_status",
        {
            "review_output": {
                "content": "FINAL_STATUS: CHANGES_REQUESTED\nFIX_ESCALATION: PROMOTE"
            },
            "fix_provider": "codex_standard",
            "frontier_provider": "codex_frontier",
            "max_review_cycles": 3,
        },
    )

    assert result["review_fix_attempt"] == 1
    assert result["fix_escalation"] == "PROMOTE"
    assert result["active_fix_provider"] == "codex_standard"


def test_structural_finding_jumps_directly_to_frontier_fix() -> None:
    result = run_node(
        "bmad-story-cycle",
        "check_review_status",
        {
            "review_output": {
                "content": "FINAL_STATUS: CHANGES_REQUESTED\nFIX_ESCALATION: FRONTIER"
            },
            "fix_provider": "codex_standard",
            "frontier_provider": "codex_frontier",
            "max_review_cycles": 3,
        },
    )

    assert result["fix_escalation"] == "FRONTIER"
    assert result["active_fix_provider"] == "codex_frontier"


def test_second_changes_requested_forces_frontier_even_without_marker() -> None:
    result = run_node(
        "bmad-story-cycle",
        "check_review_status",
        {
            "review_output": {"content": "FINAL_STATUS: CHANGES_REQUESTED"},
            "review_fix_attempt": 1,
            "fix_provider": "codex_standard",
            "frontier_provider": "codex_frontier",
            "max_review_cycles": 3,
        },
    )

    assert result["review_fix_attempt"] == 2
    assert result["fix_escalation"] == "FRONTIER"
    assert result["active_fix_provider"] == "codex_frontier"


def test_nonapproved_review_skips_the_finish_llm() -> None:
    spec = yaml.safe_load((WORKFLOWS / "bmad-story-cycle.yaml").read_text())
    node = next(node for node in spec["nodes"] if node["name"] == "check_review_status")
    blocked_route = next(
        route
        for route in node["goto"]
        if "BLOCKED" in route.get("if", "") and "in_worktree" in route.get("if", "")
    )

    assert blocked_route["to"] == "summary"


def test_exhausted_cycles_end_the_story_without_an_extra_confirmation_review() -> None:
    result = run_node(
        "bmad-story-cycle",
        "check_review_status",
        {
            "review_output": {"content": "FINAL_STATUS: CHANGES_REQUESTED"},
            "review_fix_attempt": 2,
            "max_review_cycles": 3,
        },
    )

    assert result["review_status"] == "MAX_ATTEMPTS"


# --------------------------------------------------------------------------
# ciclos de review reduzidos (0/1) + handoff manual
# --------------------------------------------------------------------------


def goto_of(workflow: str, node_name: str) -> list[dict]:
    spec = yaml.safe_load((WORKFLOWS / f"{workflow}.yaml").read_text())
    return next(node for node in spec["nodes"] if node["name"] == node_name)["goto"]


@pytest.mark.parametrize(
    ("cycles", "handoff"),
    [(0, "manual"), (1, "manual"), (2, "block"), (3, "block")],
)
def test_reduced_cycles_default_to_manual_handoff_and_full_cycles_stay_fail_closed(
    cycles: int, handoff: str
) -> None:
    result = run_node("bmad-story-cycle", "init_policy", {"max_review_cycles": cycles})

    assert result["max_review_cycles"] == cycles
    assert result["review_handoff"] == handoff


def test_explicit_handoff_wins_over_the_derived_default() -> None:
    assert (
        run_node(
            "bmad-story-cycle",
            "init_policy",
            {"max_review_cycles": 0, "review_handoff": "block"},
        )["review_handoff"]
        == "block"
    )
    assert (
        run_node(
            "bmad-story-cycle",
            "init_policy",
            {"max_review_cycles": 3, "review_handoff": "manual"},
        )["review_handoff"]
        == "manual"
    )


@pytest.mark.parametrize("bad", ["skip", "MANUAL-ish", "1"])
def test_invalid_handoff_is_refused_before_any_agent_is_spawned(bad: str) -> None:
    with pytest.raises(ValueError):
        run_node("bmad-story-cycle", "init_policy", {"review_handoff": bad})


def test_negative_cycles_are_clamped_instead_of_looping_forever() -> None:
    assert run_node("bmad-story-cycle", "init_policy", {"max_review_cycles": -2})[
        "max_review_cycles"
    ] == 0


def test_zero_cycles_skip_the_review_llm_entirely() -> None:
    result = run_node(
        "bmad-story-cycle",
        "parse_dev",
        {"dev_output": {"content": "DEV_DONE"}, "max_review_cycles": 0},
    )

    assert result["_dev_next"] == "skip_review"
    assert result["review_status"] == "SKIPPED"
    route = next(r for r in goto_of("bmad-story-cycle", "parse_dev") if "skip_review" in r.get("if", ""))
    assert route["to"] == "finish_story"


def test_one_cycle_applies_a_final_fix_and_never_reviews_again() -> None:
    verdict = run_node(
        "bmad-story-cycle",
        "check_review_status",
        {
            "review_output": {"content": "FINAL_STATUS: CHANGES_REQUESTED"},
            "max_review_cycles": 1,
            "review_handoff": "manual",
            "fix_provider": "codex_standard",
            "frontier_provider": "codex_frontier",
        },
    )

    assert verdict["review_status"] == "FINAL_FIX"
    assert verdict["active_fix_provider"] == "codex_standard"
    assert next(
        r for r in goto_of("bmad-story-cycle", "check_review_status") if "FINAL_FIX" in r.get("if", "")
    )["to"] == "fix_review"

    # ... e o fix final sai do laço em vez de voltar para o code_review.
    after_fix = run_node("bmad-story-cycle", "post_fix", dict(verdict))
    assert after_fix == {"final_fix_done": True, "review_status": "MANUAL_PENDING"}
    assert next(
        r for r in goto_of("bmad-story-cycle", "post_fix") if "MANUAL_PENDING" in r.get("if", "")
    )["to"] == "finish_story"


def test_the_final_fix_is_applied_only_once() -> None:
    result = run_node(
        "bmad-story-cycle",
        "check_review_status",
        {
            "review_output": {"content": "FINAL_STATUS: CHANGES_REQUESTED"},
            "max_review_cycles": 1,
            "review_handoff": "manual",
            "final_fix_done": True,
        },
    )

    assert result["review_status"] == "MAX_ATTEMPTS"


def test_blocked_is_fail_closed_even_under_a_manual_handoff() -> None:
    result = run_node(
        "bmad-story-cycle",
        "check_review_status",
        {
            "review_output": {"content": "FINAL_STATUS: BLOCKED"},
            "max_review_cycles": 1,
            "review_handoff": "manual",
        },
    )

    assert result["review_status"] == "BLOCKED"
    route = next(
        r
        for r in goto_of("bmad-story-cycle", "check_review_status")
        if "BLOCKED" in r.get("if", "") and "in_worktree" in r.get("if", "")
    )
    assert route["to"] == "summary"  # nunca chega ao finish: não commita, não mergeia


def committed_story_state(tmp_path: Path) -> dict:
    repo = init_repo(tmp_path / "repo")
    base = git(repo, "rev-parse", "HEAD")
    (repo / "implementation.py").write_text("implemented = True\n")
    git(repo, "add", "implementation.py")
    git(repo, "commit", "-m", "implementation")
    return {"repo_path": str(repo), "base_sha": base}


def test_manual_review_is_integrable_but_never_reported_as_completed(tmp_path: Path) -> None:
    result = run_node(
        "bmad-story-cycle",
        "summary",
        {
            **committed_story_state(tmp_path),
            "story_key": "36-1-base",
            "finish_output": {"content": "committed=true\nFINISH_DONE"},
            "review_status": "MANUAL_PENDING",
            "review_handoff": "manual",
            "max_review_cycles": 1,
        },
    )

    # Nem `completed` (ninguém aprovou) nem `incomplete` (o --fail-on-state do epic-waves
    # barraria o merge de um código que ESTÁ commitado e integrável).
    assert result["final_status"] == "manual_review"


def test_a_manual_story_that_did_not_commit_stays_incomplete(tmp_path: Path) -> None:
    result = run_node(
        "bmad-story-cycle",
        "summary",
        {
            **committed_story_state(tmp_path),
            "story_key": "36-1-base",
            "finish_output": {"content": "committed=false"},
            "review_status": "MANUAL_PENDING",
            "review_handoff": "manual",
        },
    )

    assert result["final_status"] == "incomplete"


def test_block_handoff_never_produces_a_manual_review_status(tmp_path: Path) -> None:
    result = run_node(
        "bmad-story-cycle",
        "summary",
        {
            **committed_story_state(tmp_path),
            "story_key": "36-1-base",
            "finish_output": {"content": "committed=true"},
            "review_status": "MAX_ATTEMPTS",
            "review_handoff": "block",
        },
    )

    assert result["final_status"] == "incomplete"


def test_story_summary_writes_the_receipt_the_merge_reads(tmp_path: Path) -> None:
    from the_edge_agent.bmad_epic_waves_integrate import story_sprint_status

    receipts = tmp_path / "receipts"
    run_node(
        "bmad-story-cycle",
        "summary",
        {
            **committed_story_state(tmp_path),
            "story_key": "36-1-base",
            "finish_output": {"content": "committed=true"},
            "review_status": "SKIPPED",
            "review_handoff": "manual",
            "max_review_cycles": 0,
            "receipts_dir": str(receipts),
        },
    )

    assert story_sprint_status(str(receipts), "36-1-base") == "review"
    assert story_sprint_status(str(receipts), "36-2-outra") == "done"
    assert story_sprint_status(None, "36-1-base") == "done"


def test_merge_marks_review_instead_of_done_for_a_story_nobody_approved() -> None:
    from the_edge_agent.bmad_epic_waves_integrate import mark_stories_done

    lines = ["development_status:\n", "  36-1-base: in-progress  # comentário\n", "last_updated: 1999-01-01\n"]

    out, marked = mark_stories_done(lines, ["36-1-base"], "2026-08-26", "review")

    assert marked == ["36-1-base"]
    assert out[1] == "  36-1-base: review # comentário\n"
    assert out[2] == "last_updated: 2026-08-26\n"


def test_epic_waves_passes_the_review_policy_down_to_every_story(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")

    result = run_node(
        "bmad-epic-waves",
        "build_waves",
        graph_state(repo, "DEPS: none", max_review_cycles=0),
    )

    assert result["review_handoff"] == "manual"
    assert result["review_cycles"] == 0
    for payload in result["dot_payloads"].values():
        assert payload["max_review_cycles"] == 0
        assert payload["review_handoff"] == "manual"
        assert payload["receipts_dir"]


def test_epic_waves_refuses_an_invalid_review_handoff(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")

    with pytest.raises(ValueError):
        run_node(
            "bmad-epic-waves",
            "build_waves",
            graph_state(repo, "DEPS: none", review_handoff="sometimes"),
        )


def test_stories_pending_human_review_are_not_reported_as_unintegrated(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")
    status = repo / "_bmad-output" / "implementation-artifacts"
    status.mkdir(parents=True)
    (status / "sprint-status.yaml").write_text(
        "development_status:\n  36-1-base: review\n  36-3-solta: done\n"
    )

    result = run_node(
        "bmad-epic-waves",
        "verify_epic",
        {
            "repo_path": str(repo),
            "epic_num": "36",
            "epic_key": "epic-36",
            "candidates": [{"key": "36-1-base"}, {"key": "36-3-solta"}],
            "marked_done": ["36-3-solta"],
            "marked_review": ["36-1-base"],
            "test_command": "",
        },
    )

    assert result["incomplete_keys"] == []          # integrada: não é uma story perdida
    assert result["marked_review"] == ["36-1-base"]
    assert result["all_done"] is False              # ...mas o épico não fecha sem o review


@pytest.mark.parametrize("in_flight", [True, False])
def test_generated_story_commands_use_the_correct_frozen_base_source(tmp_path, in_flight):
    import json
    from the_edge_agent.bmad_epic_waves_integrate import prepare_worktree

    repo = init_repo(tmp_path / "repo")
    base = git(repo, "rev-parse", "HEAD")
    state = graph_state(repo, "DEPS: none", dry_run=False, integrate_in_flight=in_flight,
                        worktree_base=str(tmp_path / "worktrees"),
                        receipts_dir=str(tmp_path / "receipts"), max_review_cycles=0)
    result = run_node("bmad-epic-waves", "build_waves", state)
    assert len(result["dot_payloads"]) == 3
    dot = Path(result["dot_path"]).read_text()
    for key, payload in result["dot_payloads"].items():
        assert payload["review_handoff"] == "manual"
        assert "final_status=incomplete" in dot
        if in_flight:
            assert "base_sha" not in payload
            assert f"--key {key}" in dot
            assert " prepare " in dot and " merge " in dot
        else:
            assert payload["base_sha"] == base
            assert git(Path(payload["repo_path"]), "rev-parse", "HEAD") == base
            assert " prepare " not in dot
    # A sibling advances the target after planning; only in-flight preparation
    # should observe it. Non-in-flight payloads retain their original frozen SHA.
    (repo / "sibling.py").write_text("sibling = True\n")
    git(repo, "add", "sibling.py")
    git(repo, "commit", "-m", "sibling")
    advanced = git(repo, "rev-parse", "HEAD")
    key, payload = next(iter(result["dot_payloads"].items()))
    if in_flight:
        prepare_worktree(str(repo), key, f"story/{key}", payload["repo_path"], "main", payload["receipts_dir"])
        receipt = json.loads((Path(payload["receipts_dir"]) / f"{key}.prepare.json").read_text())
        assert receipt["base"] == advanced
    else:
        assert payload["base_sha"] == base
    summary = run_node("bmad-story-cycle", "summary", {
        **payload, "review_status": "SKIPPED", "finish_output": "committed=true",
    })
    assert summary["final_status"] == "incomplete"
    assert summary["commit_reason"] == "no_commits_beyond_base"


def test_retry_refreshes_base_so_inherited_sibling_commit_does_not_prove_work(tmp_path, monkeypatch):
    from the_edge_agent.bmad_epic_waves_integrate import prepare_worktree, read_receipt

    repo = init_repo(tmp_path / "repo")
    wt = tmp_path / "worktree"
    receipts = tmp_path / "receipts"
    key = "36-1-base"
    branch = f"story/{key}"
    original_base = git(repo, "rev-parse", "HEAD")
    prepare_worktree(str(repo), key, branch, str(wt), "main", str(receipts))
    (repo / "sibling.py").write_text("sibling = True\n")
    git(repo, "add", "sibling.py")
    git(repo, "commit", "-m", "sibling")
    advanced = git(repo, "rev-parse", "HEAD")
    payloads = {key: {"repo_path": str(wt), "story_key": key, "base_sha": original_base,
                      "in_worktree": True, "receipts_dir": str(receipts),
                      "review_handoff": "manual", "max_review_cycles": 0}}
    actual_run = subprocess.run

    def no_agents(command, **kwargs):
        if "--from-dot" in command:
            return subprocess.CompletedProcess(command, 1, stdout="", stderr=f"Failed: {key}\n")
        return actual_run(command, **kwargs)

    monkeypatch.setattr(subprocess, "run", no_agents)
    run_node("bmad-epic-waves", "escalate_failed", {
        "repo_path": str(repo), "target_branch": "main", "auto_model": True,
        "run_waves_results": {"all_ok": False, "failed": [key]},
        "worktrees": [{"key": key, "branch": branch, "path": str(wt)}],
        "story_routes": {key: "small"}, "dot_payloads": payloads,
        "tea_bin": "tea", "subgraph_path": "story.yaml", "epic_key": "epic-retry-test",
    })
    assert payloads[key]["base_sha"] == advanced
    assert read_receipt(str(receipts), key, "prepare")["base"] == advanced
    summary = run_node("bmad-story-cycle", "summary", {
        **payloads[key], "review_status": "SKIPPED", "finish_output": "committed=true",
    })
    assert summary["final_status"] == "incomplete"
    assert summary["commit_reason"] == "no_commits_beyond_base"


def test_relative_receipts_directory_is_frozen_before_worktree_dispatch(tmp_path):
    repo = init_repo(tmp_path / "repo")
    result = run_node("bmad-epic-waves", "build_waves", graph_state(
        repo, "DEPS: none", dry_run=False, integrate_in_flight=True,
        worktree_base=str(tmp_path / "worktrees"), receipts_dir="../receipts",
    ))
    for payload in result["dot_payloads"].values():
        assert payload["receipts_dir"] == str(tmp_path / "receipts")


@pytest.mark.parametrize("failed_command", ["reset", "clean"])
def test_retry_preparation_failure_preserves_receipt_and_never_dispatches(
    tmp_path, monkeypatch, failed_command,
):
    from the_edge_agent.bmad_epic_waves_integrate import prepare_worktree

    repo = init_repo(tmp_path / "repo")
    wt, receipts = tmp_path / "worktree", tmp_path / "receipts"
    key, branch = "36-1-base", "story/36-1-base"
    prepare_worktree(str(repo), key, branch, str(wt), "main", str(receipts))
    receipt_path = receipts / f"{key}.prepare.json"
    previous = receipt_path.read_bytes()
    actual_run = subprocess.run
    dispatched = []

    def fail_preparation(command, **kwargs):
        if command[:2] == ["git", failed_command]:
            if kwargs.get("check"):
                raise subprocess.CalledProcessError(1, command, stderr="index locked")
            return subprocess.CompletedProcess(command, 1, stdout="", stderr="index locked")
        if "--from-dot" in command:
            dispatched.append(command)
            return subprocess.CompletedProcess(command, 1, stdout="", stderr="")
        return actual_run(command, **kwargs)

    monkeypatch.setattr(subprocess, "run", fail_preparation)
    with pytest.raises(subprocess.CalledProcessError):
        run_node("bmad-epic-waves", "escalate_failed", {
            "repo_path": str(repo), "target_branch": "main", "auto_model": True,
            "run_waves_results": {"all_ok": False, "failed": [key]},
            "worktrees": [{"key": key, "branch": branch, "path": str(wt)}],
            "story_routes": {key: "small"},
            "dot_payloads": {key: {"repo_path": str(wt), "receipts_dir": str(receipts)}},
            "tea_bin": "tea", "subgraph_path": "story.yaml",
        })
    assert receipt_path.read_bytes() == previous
    assert not dispatched
