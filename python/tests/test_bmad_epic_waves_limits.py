"""Agent liveness, configurable limits and the clean-tree retry of the epic-waves workflows."""

import json
import re
import shutil
import subprocess
import uuid
from pathlib import Path

import pytest
import yaml
from typer.testing import CliRunner

from the_edge_agent import bmad_epic_waves_batch_review as batch_review
from the_edge_agent.actions.llm_actions import _claude_stream_outcome
from the_edge_agent.cli import app
from test_bmad_epic_waves_batch_review import init_epic_repo, make_report
from test_bmad_epic_waves_safety_nets import capture_run_waves_command, git, init_repo, run_node

WORKFLOWS = Path(__file__).parents[2] / "examples/workflows"
CYCLE = WORKFLOWS / "bmad-story-cycle.yaml"

FAKE_CLAUDE = """#!/usr/bin/env python3
import json, sys, time
assert sys.argv[-3:] == ["--output-format", "stream-json", "--verbose"], sys.argv
for _ in range({events}):
    time.sleep({pause})
    print(json.dumps({{"type": "assistant", "message": {{"content": [
        {{"type": "text", "text": "working"}}, {{"type": "tool_use", "name": "Bash"}}]}}}}), flush=True)
result = {result!r}
if result is not None:
    print(json.dumps(result), flush=True)
sys.exit({code})
"""
DONE = {"type": "result", "is_error": False, "result": "DEV_DONE",
        "usage": {"input_tokens": 3, "output_tokens": 4}, "total_cost_usd": 0.5}


def run_dev(tmp_path, events=1, pause=0.0, result=DONE, code=0, source=None, with_output=False, **state):
    """Run the real dev_story node, and its real provider, against a fake claude."""
    fake = tmp_path / "claude"
    fake.write_text(source or FAKE_CLAUDE.format(events=events, pause=pause, result=result, code=code))
    fake.chmod(0o755)
    spec = yaml.safe_load(CYCLE.read_text())
    spec["nodes"] = [n for n in spec["nodes"] if n["name"] == "dev_story"]
    out = tmp_path / "out.json"
    spec["nodes"].append({"name": "save", "run": (
        f"import json\nopen({str(out)!r}, 'w').write(json.dumps(state['dev_output']))\nreturn {{}}\n")})
    spec["edges"] = [{"from": "__start__", "to": "dev_story"}, {"from": "dev_story", "to": "save"},
                     {"from": "save", "to": "__end__"}]
    path = tmp_path / "dev.yaml"
    path.write_text(yaml.safe_dump(spec))
    outcome = CliRunner().invoke(app, ["run", str(path), "--input", json.dumps({
        "dev_harness_family": "claude", "dev_harness_command": str(fake), "story_key": "1-1-a", **state})])
    assert out.exists(), outcome.output
    dev = json.loads(out.read_text())
    return (dev, outcome.output) if with_output else dev


def test_a_working_claude_outlives_the_idle_limit(tmp_path):
    out = run_dev(tmp_path, events=8, pause=0.6, dev_idle_timeout=4)
    assert out["content"] == "DEV_DONE"
    assert out["usage"]["total_tokens"] == 7 and out["cost_usd"] == 0.5


def test_a_silent_claude_is_still_stopped(tmp_path):
    out = run_dev(tmp_path, events=1, pause=20, dev_idle_timeout=1)
    assert "idle-timed out after 1s" in out["error"]


def test_dev_timeout_limits_the_total_time(tmp_path):
    out = run_dev(tmp_path, events=100, pause=0.3, dev_timeout=2)
    assert "timed out after 2" in out["error"]


@pytest.mark.parametrize("result,code,expected", [
    (None, 0, "no result event"),
    ({"type": "result", "is_error": True, "result": "usage limit"}, 0, "usage limit"),
    ({"type": "result", "is_error": True, "result": "usage limit"}, 1, "usage limit"),
    ({"type": "result", "is_error": False, "subtype": "error_max_turns"}, 0, "error_max_turns"),
])
def test_a_stream_without_a_good_result_is_an_error(tmp_path, result, code, expected):
    out = run_dev(tmp_path, result=result, code=code)
    assert out["success"] is False and expected in out["error"]


@pytest.mark.parametrize("name", ["bmad-story-cycle.yaml", "bmad-epic-waves.yaml"])
def test_every_claude_provider_streams_its_events(name):
    providers = yaml.safe_load((WORKFLOWS / name).read_text())["settings"]["shell_providers"]
    claude = {k: v["args"] for k, v in providers.items() if v["command"] == "claude"}
    assert claude
    for provider, args in claude.items():
        assert args[-3:] == ["--output-format", "stream-json", "--verbose"], provider


def test_an_error_names_the_cause_beside_a_warning(tmp_path):
    source = """#!/usr/bin/env python3
import json, sys
print("deprecated flag", file=sys.stderr)
print(json.dumps({"type": "result", "is_error": True, "result": "usage limit"}))
sys.exit(1)
"""
    out = run_dev(tmp_path, source=source)
    assert "deprecated flag" in out["error"] and "usage limit" in out["error"]


@pytest.mark.parametrize("separator", ["\u2028", "\u2029", "\x85"])
def test_a_line_separator_in_the_text_does_not_cut_the_event(separator):
    line = json.dumps({"type": "result", "result": f"a{separator}b"}, ensure_ascii=False)
    result, error = _claude_stream_outcome(line + "\n")
    assert error == "" and result["result"] == f"a{separator}b"


def test_a_failure_before_the_first_event_keeps_its_text():
    result, error = _claude_stream_outcome('{"type": "system"}\nInvalid API key\n')
    assert result is None and "Invalid API key" in error and "system" not in error


def test_the_terminal_shows_text_and_tools_and_not_json(tmp_path):
    """One event is longer than a read of 4096 bytes, and the last line has no newline."""
    source = """#!/usr/bin/env python3
import json, sys
print("plain one"); print("plain two")
print(json.dumps({"type": "assistant", "message": {"content": [
    {"type": "text", "text": "x" * 9000 + "END"}, {"type": "tool_use", "name": "Bash"}]}}))
sys.stdout.write(json.dumps({"type": "result", "result": "LAST"}))
"""
    shown = run_dev(tmp_path, source=source, with_output=True)[1]
    assert "plain one\nplain two\n" in shown
    assert "x" * 9000 + "END\n[Bash]\n" in shown and "LAST\n" in shown
    assert '"type"' not in shown


def build_waves(tmp_path, **state):
    repo = init_repo(tmp_path / "repo")
    return run_node("bmad-epic-waves", "build_waves", {
        "repo_path": str(repo), "epic_key": f"epic-{uuid.uuid4().hex[:6]}", "epic_num": 1, "dry_run": True,
        "candidates": [{"key": "1-1-a", "title": "a", "epic_num": 1}], "deps": {"1-1-a": []},
        "subgraph_path": str(CYCLE), **state})


@pytest.mark.parametrize("given,expected", [
    ({}, (7200, 1800)), ({"dev_timeout": 9000, "dev_idle_timeout": "2400"}, (9000, 2400))])
def test_the_dev_limits_reach_the_story(tmp_path, given, expected):
    dot = Path(build_waves(tmp_path, **given)["dot_path"]).read_text()
    payload = json.loads(Path(re.search(r"--input @(\S+)", dot)[1]).read_text())
    assert (payload["dev_timeout"], payload["dev_idle_timeout"]) == expected


@pytest.mark.parametrize("name", ["dev_timeout", "dev_idle_timeout", "suite_timeout"])
@pytest.mark.parametrize("value", [-1, "2h"])
def test_an_invalid_limit_stops_before_the_stories(tmp_path, name, value):
    with pytest.raises(ValueError, match=name):
        build_waves(tmp_path, **{name: value})


def test_a_missing_story_cycle_stops_before_the_stories(tmp_path):
    with pytest.raises(FileNotFoundError, match="subgraph_path"):
        build_waves(tmp_path, subgraph_path=str(tmp_path / "none.yaml"))


@pytest.mark.parametrize("dev_timeout,expected", [(None, None), (7200, None), (30000, "99600")])
def test_a_longer_dev_limit_widens_the_node_limit(tmp_path, monkeypatch, dev_timeout, expected):
    command, _ = capture_run_waves_command(tmp_path, monkeypatch, {"dev_timeout": dev_timeout})
    found = command[command.index("--dot-node-timeout") + 1] if "--dot-node-timeout" in command else None
    assert found == expected


def test_the_suite_limit_reaches_the_batch_review(tmp_path, monkeypatch):
    seen = []

    def capture(config, **_):
        seen.append(config)
        return {}

    monkeypatch.setattr(batch_review, "execute_batch_review", capture)
    repo = init_repo(tmp_path / "repo")
    run_node("bmad-epic-waves", "batch_review", {
        "repo_path": str(repo), "review_mode": "batch_end", "marked_review": ["1-1-a"],
        "review_harness": "claude", "test_command": "true", "suite_timeout": 4321})
    assert seen[0].test_timeout == 4321 and seen[0].fix_timeout == 3600


def test_verify_epic_obeys_the_suite_timeout(tmp_path, capsys):
    repo = init_repo(tmp_path / "repo")
    state = {"repo_path": str(repo), "epic_key": "epic-1", "epic_num": 1, "test_command": "sleep 2",
             "candidates": [], "merge_conflicts": []}
    run_node("bmad-epic-waves", "verify_epic", {**state, "suite_timeout": 1})
    assert "timed out after 1 seconds" in capsys.readouterr().out


# --- one more finish for a dirty tree ----------------------------------------


@pytest.fixture
def story(tmp_path):
    repo = init_repo(tmp_path / "repo")
    base = git(repo, "rev-parse", "HEAD")
    (repo / "code.py").write_text("answer = 42\n")
    git(repo, "add", "code.py")
    git(repo, "commit", "-m", "implementation")
    return repo, {"repo_path": str(repo), "in_worktree": True, "base_sha": base,
                  "finish_output": "committed=true\nFINISH_DONE"}


def check_finish(state):
    return run_node("bmad-story-cycle", "check_finish", state)


def test_a_dirty_tree_goes_back_to_finish_once(story):
    repo, state = story
    (repo / "left.py").write_text("x = 1\n")
    out = check_finish(state)
    assert out["_finish_next"] == "retry" and "left.py" in out["finish_dirty"]
    assert check_finish({**state, **out})["_finish_next"] == "summary"
    assert (repo / "left.py").exists()


def test_a_clean_tree_or_a_refused_commit_goes_to_the_summary(story):
    repo, state = story
    assert check_finish(state)["_finish_next"] == "summary"
    (repo / "foreign.py").write_text("x = 1\n")
    refused = {**state, "finish_output": "committed=false\nFINISH_DONE"}
    assert check_finish(refused)["_finish_next"] == "summary"


def test_the_second_finish_gets_the_files_and_the_story_completes(story, tmp_path, monkeypatch):
    """The real nodes, route and prompt: the fake agent commits only after the dirty-tree warning."""
    repo, state = story
    calls = tmp_path / "calls"
    fake = tmp_path / "claude"
    fake.write_text(f"""#!/usr/bin/env python3
import json, pathlib, subprocess, sys
prompt = " ".join(sys.argv)
with open({str(calls)!r}, "a") as log:
    log.write("dirty\\n" if "left.py" in prompt else "first\\n")
if "left.py" in prompt:
    subprocess.run(["git", "add", "left.py"], check=True)
    subprocess.run(["git", "commit", "-qm", "left"], check=True)
else:
    pathlib.Path("left.py").write_text("x = 1")
print(json.dumps({{"type": "result", "result": "committed=true FINISH_DONE"}}))
""")
    fake.chmod(0o755)
    spec = yaml.safe_load(CYCLE.read_text())
    names = {"finish_story", "check_finish", "summary"}
    spec["nodes"] = [n for n in spec["nodes"] if n["name"] in names]
    spec["edges"] = [{"from": "__start__", "to": "finish_story"}] + [
        e for e in spec["edges"] if e["from"] in names]
    path = tmp_path / "finish.yaml"
    path.write_text(yaml.safe_dump(spec))
    monkeypatch.chdir(repo)
    state = {k: v for k, v in state.items() if k != "finish_output"}
    outcome = CliRunner().invoke(app, ["run", str(path), "--input", json.dumps({
        **state, "story_key": "1-1-a", "review_status": "APPROVED", "review_handoff": "block",
        "dev_harness_family": "claude", "dev_harness_command": str(fake)})])
    assert calls.read_text().split() == ["first", "dirty"], outcome.output
    assert "final_status=completed" in outcome.output
    assert git(repo, "status", "--porcelain") == ""


def test_the_list_of_dirty_files_has_a_limit(story):
    repo, state = story
    for n in range(60):
        (repo / f"f{n:02}.py").write_text("x")
    dirty = check_finish(state)["finish_dirty"].splitlines()
    assert len(dirty) == 51 and "e mais 10" in dirty[-1]


# --- exact tmux targets ------------------------------------------------------


@pytest.mark.skipif(shutil.which("tmux") is None, reason="tmux is not installed")
def test_a_window_with_the_name_of_the_session_does_not_take_the_nodes(tmp_path, monkeypatch):
    """A caller that sits in a window named like the DOT session must not receive the nodes."""
    monkeypatch.setattr("the_edge_agent.cli.DOT_POLL_INTERVAL", 0.1)
    monkeypatch.setenv("TMUX_TMPDIR", str(tmp_path))  # a private tmux server
    monkeypatch.delenv("TMUX", raising=False)
    name = f"tea-{uuid.uuid4().hex[:8]}"
    shell = "bash --norc --noprofile"
    subprocess.run(["tmux", "new-session", "-d", "-s", "caller", "-n", name, shell], check=True)
    try:
        info = subprocess.run(["tmux", "display-message", "-p", "-t", "caller", "#{socket_path},#{pid},0 #{pane_id}"],
                              check=True, capture_output=True, text=True).stdout.split()
        monkeypatch.setenv("TMUX", info[0])
        monkeypatch.setenv("TMUX_PANE", info[1])
        log = tmp_path / "log"
        dot = tmp_path / "g.dot"
        dot.write_text('digraph g { a [label="a" shape=box command="tmux display-message -p '
                       f"-t $TMUX_PANE '#S' > {log}\"]; }}\n")
        out = CliRunner().invoke(app, ["run", "--from-dot", str(dot), "--dot-session", name, "--dot-node-timeout", "15"])
        assert out.exit_code == 0, out.output
        assert log.read_text().strip() == name
    finally:
        subprocess.run(["tmux", "kill-server"])


@pytest.mark.parametrize("node", ["run_waves", "escalate_failed"])
def test_a_timeout_kills_only_the_exact_session(node):
    """`kill-session -t epic-1` also matches `epic-10` when `epic-1` is gone."""
    text = (WORKFLOWS / "bmad-epic-waves.yaml").read_text()
    code = next(n["run"] for n in yaml.safe_load(text)["nodes"] if n["name"] == node)
    targets = re.findall(r'"kill-session",\s*"-t",\s*(f?"[^"]*"|\w+)', code)
    assert targets and all(t.startswith('f"={') for t in targets)


def test_no_tmux_command_uses_a_bare_session_target():
    source = (Path(__file__).parents[1] / "src/the_edge_agent/cli.py").read_text()
    commands = re.findall(r"tmux (?:has-session|new-window|list-windows|kill-window) -t (\S)", source)
    assert commands and set(commands) == {"="}


# --- the story cycle comes from the running code -----------------------------


def test_a_venv_outside_the_checkout_uses_the_cycle_of_its_own_code(tmp_path, capsys):
    """A fixed fallback path mixed the new engine with the story cycle of another checkout."""
    repo = init_repo(tmp_path / "repo")
    tea = tmp_path / "elsewhere/bin/tea"
    tea.parent.mkdir(parents=True)
    tea.touch()
    out = run_node("bmad-epic-waves", "build_waves", {
        "repo_path": str(repo), "epic_key": f"epic-{uuid.uuid4().hex[:6]}", "epic_num": 1, "dry_run": True,
        "candidates": [{"key": "1-1-a", "title": "a", "epic_num": 1}], "deps": {"1-1-a": []}, "tea_bin": str(tea),
    })
    assert str(CYCLE.resolve()) in Path(out["dot_path"]).read_text()
    assert f"Ciclo da story: {CYCLE.resolve()}" in capsys.readouterr().out


# --- batch review: the reviewer and the fix agent are also claude -p processes ---


def fake_provider(tmp_path, body):
    fake = tmp_path / "claude"
    fake.write_text("#!/usr/bin/env python3\nimport json, sys, time\nsys.stdin.read()\n" + body)
    fake.chmod(0o755)
    return str(fake)


@pytest.mark.parametrize("kind", ["review", "fix"])
def test_batch_review_claude_commands_stream_events(kind):
    spec = batch_review.ProviderSpec("claude", "claude-opus-5", effort="high")
    cmd = (
        batch_review.build_review_command(spec)
        if kind == "review"
        else batch_review.build_fix_command("claude", "claude-opus-5")
    )
    at = cmd.index("--output-format")
    assert cmd[at + 1] == "stream-json" and "--verbose" in cmd


def test_batch_review_keeps_a_working_claude_alive_and_returns_its_final_text(tmp_path):
    exe = fake_provider(
        tmp_path,
        """for _ in range(8):
    time.sleep(0.6)
    print(json.dumps({"type": "assistant", "message": {"content": []}}), flush=True)
print(json.dumps({"type": "result", "is_error": False, "result": "| table |"}))
""",
    )
    cmd = [exe, "--output-format", "stream-json"]
    got = batch_review._run_provider_cli(
        cmd, prompt="p", cwd=tmp_path, timeout=30, idle_timeout=4
    )
    assert got == (0, "| table |", "")


@pytest.mark.parametrize(
    "line, expected",
    [
        ({"type": "assistant"}, "no result event"),
        ({"type": "result", "is_error": True, "result": "API Error"}, "API Error"),
    ],
)
def test_batch_review_stream_without_a_good_result_fails_closed(tmp_path, line, expected):
    exe = fake_provider(tmp_path, f"print({json.dumps(line)!r})\n")
    rc, stdout, stderr = batch_review._run_provider_cli(
        [exe, "stream-json"], prompt="p", cwd=tmp_path, timeout=30, idle_timeout=30
    )
    assert rc != 0 and stdout == "" and expected in stderr


@pytest.mark.parametrize(
    "timeout, idle, expected", [(30, 0.5, "0.5s with no output"), (0.5, 30, "0.5s")]
)
def test_batch_review_timeout_names_the_limit_that_fired(tmp_path, timeout, idle, expected):
    exe = fake_provider(tmp_path, "time.sleep(60)\n")
    with pytest.raises(subprocess.TimeoutExpired) as caught:
        batch_review._run_provider_cli(
            [exe], prompt="p", cwd=tmp_path, timeout=timeout, idle_timeout=idle
        )
    assert batch_review._timeout_detail(caught.value) == expected


def fake_report(text):
    return f"print(json.dumps({{'type': 'assistant'}}))\nprint(json.dumps({{'type': 'result', 'result': {text!r}}}))\n"


def test_the_default_runners_return_the_text_and_not_the_events(tmp_path):
    exe = fake_provider(tmp_path, fake_report("the report"))
    spec = batch_review.ProviderSpec("claude", "claude-opus-5", effort="high", command=exe)
    assert batch_review.default_review_runner(spec, "p", tmp_path, "b1", 1) == (0, "the report", "")
    assert batch_review.default_fix_runner(
        "claude", "claude-opus-5", "p", tmp_path, 30, command=exe) == (0, "the report", "")


def test_the_round_log_and_the_halt_reason_name_the_silence_limit(tmp_path):
    repo, base, tips = init_epic_repo(tmp_path, {"1-1-a": {"a.py": "A = 1\n"}})

    def silent(*_, **__):
        raise subprocess.TimeoutExpired("claude", 1500, stderr="idle-timed out after 1500s with no output")

    def config(name):
        return batch_review.BatchReviewConfig(
            repo_path=repo, story_keys=["1-1-a"], target_branch="main", run_base_head=base, merged_tips=tips,
            output_dir=str(tmp_path / name), providers=[batch_review.ProviderSpec("claude", "m")],
            max_rounds=2, auto_fix=True, test_command="true")

    batch_review.execute_batch_review(
        config("a"), epic_key="epic-1", review_runner=silent, fix_runner=silent, retry_delay_seconds=0)
    logs = "".join(p.read_text(errors="replace") for p in (tmp_path / "a").rglob("*.err*"))
    assert "TIMEOUT 1500s with no output" in logs

    report = make_report([("1-1", "CHANGES_REQUESTED", 1, 0, 0, "x")])
    summary = batch_review.execute_batch_review(
        config("b"), epic_key="epic-1", review_runner=lambda *_, **__: (0, report, ""),
        fix_runner=silent, retry_delay_seconds=0)
    assert "timed out after 1500s with no output" in summary["halt_reason"]
