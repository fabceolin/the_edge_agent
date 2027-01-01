"""Tests for ``tea run --from-dot --dot-schedule waves|ready``.

Execution tests use real tmux, one uniquely named session per test. The session
runs a bare bash so that the user's shell startup files and history stay out.
"""

import re
import shutil
import subprocess
import uuid

import pytest
from typer.testing import CliRunner

from the_edge_agent.cli import app

runner = CliRunner()

needs_tmux = pytest.mark.skipif(
    shutil.which("tmux") is None, reason="tmux is not installed"
)


class DotRun:
    """Runs DOT graphs in one tmux session and records node start/end events."""

    def __init__(self, tmp_path, session):
        self._log = tmp_path / "events.log"
        self._dot = tmp_path / "graph.dot"
        self._session = session

    def node(self, node_id, body="true", label=None):
        """Declare a node that logs its start, runs ``body`` and logs its end."""
        command = (
            f"echo {node_id} start >> {self._log}; {body} "
            f"&& echo {node_id} end >> {self._log}"
        )
        return f'{node_id} [label="{label or node_id}" shape=box command="{command}"];'

    def run(self, statements, *options):
        self._dot.write_text("digraph g {\n" + "\n".join(statements) + "\n}\n")
        return runner.invoke(
            app,
            [
                "run",
                "--from-dot",
                str(self._dot),
                "--dot-session",
                self._session,
                # Bounds the test if a finished window is not detected.
                "--dot-node-timeout",
                "30",
                *options,
            ],
        )

    @property
    def events(self):
        return self._log.read_text().splitlines() if self._log.exists() else []

    def assert_order(self, first, second):
        events = self.events
        assert first in events and second in events, events
        assert events.index(first) < events.index(second), events


@pytest.fixture
def dot_run(tmp_path, monkeypatch):
    monkeypatch.setattr("the_edge_agent.cli.DOT_POLL_INTERVAL", 0.1)
    session = f"tea-test-{uuid.uuid4().hex[:8]}"
    shell = "bash --norc --noprofile"
    subprocess.run(
        ["tmux", "new-session", "-d", "-s", session, "-e", "HISTFILE=/dev/null", shell],
        check=True,
    )
    try:
        subprocess.run(
            ["tmux", "set-option", "-t", session, "default-command", shell], check=True
        )
        yield DotRun(tmp_path, session)
    finally:
        subprocess.run(["tmux", "kill-session", "-t", f"={session}"], check=False)


def slow_sibling_graph(dot_run):
    return [dot_run.node("A"), dot_run.node("B", "sleep 4"), dot_run.node("C"), "A -> C;"]


def failing_graph(dot_run):
    return [
        dot_run.node("A", "false"),
        dot_run.node("B"),
        dot_run.node("C"),
        dot_run.node("D"),
        "A -> C;",
        "B -> D;",
    ]


@needs_tmux
def test_ready_starts_dependent_before_unrelated_slow_node_ends(dot_run):
    result = dot_run.run(slow_sibling_graph(dot_run), "--dot-schedule", "ready")

    assert result.exit_code == 0, result.output
    dot_run.assert_order("C start", "B end")
    assert "Nodes: 3/3 succeeded" in result.output


@needs_tmux
def test_waves_remains_the_default(dot_run):
    result = dot_run.run(slow_sibling_graph(dot_run))

    assert result.exit_code == 0, result.output
    dot_run.assert_order("B end", "C start")


@needs_tmux
def test_ready_failure_prunes_only_descendants(dot_run):
    result = dot_run.run(
        failing_graph(dot_run),
        "--dot-schedule",
        "ready",
        "--dot-dependency-safe-continue",
    )

    assert result.exit_code == 1, result.output
    assert "D end" in dot_run.events
    assert "C start" not in dot_run.events
    assert "Dependency-blocked: C [id=C]" in result.output
    assert "Not started:" not in result.output


@needs_tmux
def test_ready_stop_reports_not_started(dot_run):
    result = dot_run.run(
        failing_graph(dot_run), "--dot-schedule", "ready", "--dot-max-parallel", "1"
    )

    assert result.exit_code == 1, result.output
    assert dot_run.events == ["A start"]
    for node_id in ("B", "C", "D"):
        assert f"Not started: {node_id} [id={node_id}]" in result.output
    assert "Skipped phases" not in result.output


@needs_tmux
def test_ready_legacy_continues_past_failure(dot_run):
    result = dot_run.run(
        failing_graph(dot_run),
        "--dot-schedule",
        "ready",
        "--no-dot-stop-on-failure",
    )

    assert result.exit_code == 1, result.output
    assert {"C end", "D end"} <= set(dot_run.events)


@needs_tmux
def test_ready_node_without_command_fails_and_prunes(dot_run):
    result = dot_run.run(
        ['A [label="A" shape=box];', dot_run.node("C"), "A -> C;"],
        "--dot-schedule",
        "ready",
        "--dot-dependency-safe-continue",
    )

    assert result.exit_code == 1, result.output
    assert "Failed: A (No command)" in result.output
    assert "Dependency-blocked: C [id=C]" in result.output
    assert dot_run.events == []


@needs_tmux
def test_ready_stop_starts_nothing_after_node_without_command(dot_run):
    result = dot_run.run(
        ['A [label="A" shape=box];', dot_run.node("B"), dot_run.node("C"), "A -> C;"],
        "--dot-schedule",
        "ready",
    )

    assert result.exit_code == 1, result.output
    assert "Failed: A (No command)" in result.output
    assert dot_run.events == []
    assert "Starting: B" not in result.output
    assert "Not started: B [id=B]" in result.output
    assert "Not started: C [id=C]" in result.output


@needs_tmux
def test_ready_detects_finish_of_prefix_named_window(dot_run):
    # The windows are s_1_0 .. s_1_10, and "s_1_1" is a prefix of "s_1_10".
    nodes = [dot_run.node(f"n{i}", label="s") for i in range(1, 11)]
    nodes.append(dot_run.node("n11", "sleep 4", label="s"))
    result = dot_run.run(
        [*nodes, dot_run.node("Z"), "n2 -> Z;"],
        "--dot-schedule",
        "ready",
        "--dot-max-parallel",
        "11",
    )

    assert result.exit_code == 0, result.output
    dot_run.assert_order("Z start", "n11 end")


@needs_tmux
def test_ready_honours_start_from(dot_run):
    result = dot_run.run(
        [dot_run.node("A"), dot_run.node("C"), "A -> C;"],
        "--dot-schedule",
        "ready",
        "--dot-start-from",
        "C",
    )

    assert result.exit_code == 0, result.output
    assert dot_run.events == ["C start", "C end"]
    assert "Nodes: 1/1 succeeded, 1 skipped" in result.output


@needs_tmux
def test_ready_honours_start_step(dot_run):
    result = dot_run.run(
        [dot_run.node("A"), dot_run.node("B"), dot_run.node("C"), "A -> C;", "B -> C;"],
        "--dot-schedule", "ready", "--dot-start-step", "2",
    )

    assert result.exit_code == 0, result.output
    assert dot_run.events == ["B start", "B end", "C start", "C end"]


def test_dry_run_prints_schedule(tmp_path):
    result = DotRun(tmp_path, "unused").run(
        ['A [label="A" shape=box command="true"];'],
        "--dot-dry-run",
        "--dot-schedule",
        "ready",
    )

    assert result.exit_code == 0, result.output
    assert "Schedule: ready" in result.output
    assert "Phase 1" in result.output


def test_invalid_schedule_is_rejected(tmp_path):
    result = DotRun(tmp_path, "unused").run(
        ['A [label="A" shape=box command="true"];'],
        "--dot-dry-run",
        "--dot-schedule",
        "fast",
    )

    output = re.sub(r"\x1b\[[0-9;]*m", "", result.output)
    assert result.exit_code != 0
    assert "No such option" not in output
    assert "waves" in output and "ready" in output
