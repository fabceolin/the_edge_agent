"""Tests for harness-agnostic CLI resolution across BMAD workflows and llm.call."""

from __future__ import annotations

import json
import shutil
import subprocess
import sys
import textwrap
from pathlib import Path
from unittest.mock import MagicMock, patch

import pytest
import yaml
from jinja2 import Template

from the_edge_agent.actions.llm_actions import register_actions
from the_edge_agent.bmad_epic_waves_batch_review import (
    ProviderSpec,
    build_fix_command,
    build_review_command,
    normalize_provider_spec,
    resolve_review_providers,
)
from the_edge_agent.bmad_harness import (
    HarnessSpec,
    default_dev_model,
    default_review_model,
    resolve_harness,
)

ROOT = Path(__file__).parents[2]
WORKFLOWS = ROOT / "examples/workflows"


def run_node(workflow: str, name: str, state: dict):
    spec = yaml.safe_load((WORKFLOWS / f"{workflow}.yaml").read_text(encoding="utf-8"))
    code = next(node["run"] for node in spec["nodes"] if node["name"] == name)
    namespace: dict = {}
    exec("def node(state):\n" + textwrap.indent(code, "    "), namespace)
    return namespace["node"](state)


def git(repo: Path, *args: str) -> str:
    return subprocess.run(
        ["git", *args], cwd=repo, capture_output=True, text=True, check=True
    ).stdout.strip()


def init_repo(path: Path) -> Path:
    path.mkdir(parents=True, exist_ok=True)
    git(path, "init", "-b", "main")
    git(path, "config", "user.name", "Test")
    git(path, "config", "user.email", "test@example.com")
    (path / "base.txt").write_text("base\n", encoding="utf-8")
    git(path, "add", "base.txt")
    git(path, "commit", "-m", "base")
    return path


# ---------------------------------------------------------------------------
# bmad_harness.resolve_harness
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    ("raw", "command", "expected_family", "expected_cmd"),
    [
        (None, "", "agy", "agy"),
        ("", "", "agy", "agy"),
        ("agy", "", "agy", "agy"),
        ("claude", "", "claude", "claude"),
        ("codex", "", "codex", "codex"),
        ("claude-b", "", "claude", "claude-b"),
        ("claude_work", "", "claude", "claude_work"),
        ("claude2", "", "claude", "claude2"),
        ("/home/ubuntu/.local/bin/claude-b", "", "claude", "/home/ubuntu/.local/bin/claude-b"),
        ("agy-beta", "", "agy", "agy-beta"),
        ("codex-work", "", "codex", "codex-work"),
        ("claude:/opt/wrappers/acct-b", "", "claude", "/opt/wrappers/acct-b"),
        ("codex:my-openai-cli", "", "codex", "my-openai-cli"),
        ("agy:antigravity-dev", "", "agy", "antigravity-dev"),
        ("claude", "claude-b", "claude", "claude-b"),
        ("claude-b", "/custom/claude-c", "claude", "/custom/claude-c"),
        ("", "claude-b", "claude", "claude-b"),
        ("", "/opt/custom-unknown", "agy", "/opt/custom-unknown"),
    ],
)
def test_resolve_harness_variants(
    raw: str | None,
    command: str,
    expected_family: str,
    expected_cmd: str,
) -> None:
    spec = resolve_harness(raw, command=command)
    assert isinstance(spec, HarnessSpec)
    assert spec.family == expected_family
    assert spec.command == expected_cmd


@pytest.mark.parametrize("bad", ["unknown", "gemini", "claude:", "foo:bar", "my-wrapper"])
def test_resolve_harness_rejects_unrecognized_values_fail_closed(bad: str) -> None:
    with pytest.raises(ValueError, match="dev_harness inválido"):
        resolve_harness(bad, field_name="dev_harness")


def test_default_models_follow_resolved_family() -> None:
    assert default_dev_model("claude-b") == "claude-opus-5"
    assert default_dev_model("codex:/opt/codex-2") == "gpt-5.6-sol"
    assert default_dev_model("agy-next") == "gemini-4-neon-xhigh"
    assert default_review_model("claude-b") == "claude-opus-5"
    assert default_review_model("agy-next") == "claude-opus-5-5-high"


# ---------------------------------------------------------------------------
# llm_actions shell_command override
# ---------------------------------------------------------------------------


@patch("subprocess.Popen")
def test_llm_call_shell_command_overrides_configured_binary(mock_popen) -> None:
    mock_proc = MagicMock()
    mock_proc.returncode = 0
    mock_proc.communicate.return_value = ("Hello from claude-b", "")
    mock_popen.return_value = mock_proc

    engine = MagicMock()
    engine.shell_providers = {
        "claude_frontier": {
            "command": "claude",
            "args": ["-p", "{prompt}", "--model", "claude-fable-5", "--effort", "xhigh"],
        }
    }
    engine.actions_registry = {}
    registry = {}
    register_actions(registry, engine)

    result = registry["llm.call"](
        state={},
        messages=[{"role": "user", "content": "Hi"}],
        provider="shell",
        shell_provider="claude_frontier",
        shell_command="claude-b",
    )

    assert result["content"] == "Hello from claude-b"
    cmd = mock_popen.call_args[0][0]
    assert cmd[0] == "claude-b"
    assert "--model" in cmd and "claude-fable-5" in cmd


@patch("subprocess.Popen")
def test_llm_call_empty_shell_command_keeps_provider_default(mock_popen) -> None:
    mock_proc = MagicMock()
    mock_proc.returncode = 0
    mock_proc.communicate.return_value = ("Default claude", "")
    mock_popen.return_value = mock_proc

    engine = MagicMock()
    engine.shell_providers = {}
    engine.actions_registry = {}
    registry = {}
    register_actions(registry, engine)

    registry["llm.call"](
        state={},
        messages=[{"role": "user", "content": "Hi"}],
        provider="shell",
        shell_provider="claude",
        shell_command="",
    )

    assert mock_popen.call_args[0][0][0] == "claude"


@patch("subprocess.Popen")
def test_llm_stream_shell_command_overrides_configured_binary(mock_popen) -> None:
    mock_proc = MagicMock()
    mock_proc.returncode = 0
    mock_stdout = MagicMock()
    lines = iter(["chunk\n", ""])
    mock_stdout.readline.side_effect = lambda: next(lines)
    mock_stdout.read.return_value = ""
    mock_proc.stdout = mock_stdout
    mock_proc.stderr = MagicMock(read=MagicMock(return_value=""))
    mock_proc.stdin = MagicMock()
    mock_proc.wait.return_value = 0
    mock_popen.return_value = mock_proc

    engine = MagicMock()
    engine.shell_providers = {}
    engine.actions_registry = {}
    registry = {}
    register_actions(registry, engine)

    result = registry["llm.stream"](
        state={},
        messages=[{"role": "user", "content": "Hi"}],
        provider="shell",
        shell_provider="claude",
        shell_command="claude-b",
    )

    assert result["streamed"] is True
    assert mock_popen.call_args[0][0][0] == "claude-b"


# ---------------------------------------------------------------------------
# Batch review harness-agnostic provider specs & commands
# ---------------------------------------------------------------------------


def test_batch_review_accepts_wrapper_harnesses_and_same_family_dual_pools(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    # Account A + Account B of Claude as primary + fallback MUST stay distinct.
    pools, fallbacks = resolve_review_providers(
        review_harness="claude",
        review_fallback_harness="claude-b",
        max_parallel=2,
    )
    assert len(pools) == 1 and pools[0].harness == "claude" and pools[0].executable == "claude"
    assert len(fallbacks) == 1 and fallbacks[0].harness == "claude" and fallbacks[0].executable == "claude-b"
    assert fallbacks[0].label() == "claude-b:claude-opus-5"

    # Dual pool with wrapper string + explicit dict command override.
    dual, _ = resolve_review_providers(
        batch_review_providers=[
            "claude-b",
            {"harness": "codex", "command": "/opt/bin/codex-work", "model": "gpt-6-luna", "sandbox": "config"},
        ]
    )
    assert [p.label() for p in dual] == ["claude-b:claude-opus-5", "/opt/bin/codex-work:gpt-6-luna"]

    claude_cmd = build_review_command(dual[0])
    assert claude_cmd[0] == "claude-b"
    assert "--disallowedTools" in claude_cmd

    codex_cmd = build_review_command(dual[1], tmp_path / "out.md")
    assert codex_cmd[0] == "/opt/bin/codex-work"
    assert "-s" not in codex_cmd  # sandbox="config" delegates to ~/.codex/config.toml

    # Env override for Codex sandbox without breaking default read-only.
    monkeypatch.setenv("TEA_CODEX_REVIEW_SANDBOX", "config")
    env_codex_cmd = build_review_command(ProviderSpec("codex-2", "gpt-6-luna"))
    assert env_codex_cmd[:2] == ["codex-2", "exec"]
    assert "-s" not in env_codex_cmd

    # Fix command accepts wrapper directly or family:binary.
    assert build_fix_command("claude-b", "")[0] == "claude-b"
    assert build_fix_command("claude:/opt/bin/my-claude", "claude-opus-5")[0] == "/opt/bin/my-claude"

    # Dict with command-only prefix inference also works.
    spec = normalize_provider_spec({"command": "claude-b", "workers": 3})
    assert spec.harness == "claude" and spec.executable == "claude-b" and spec.workers == 3


# ---------------------------------------------------------------------------
# BMAD YAML workflows end-to-end harness propagation
# ---------------------------------------------------------------------------


def test_bmad_epic_waves_and_subgraphs_propagate_claude_b_harness(tmp_path: Path, capsys) -> None:
    repo = init_repo(tmp_path / "repo")
    ss_dir = repo / "_bmad-output/implementation-artifacts"
    ss_dir.mkdir(parents=True)
    (ss_dir / "sprint-status.yaml").write_text(
        "development_status:\n  epic-99: in-progress\n  99-1-alpha: ready-for-dev\n",
        encoding="utf-8",
    )
    (ss_dir / "99-1-alpha.md").write_text("# Story 99-1: Alpha\n", encoding="utf-8")

    disc = run_node(
        "bmad-epic-waves",
        "discover_epic",
        {
            "arg": "epic-99",
            "repo_path": str(repo),
            "dry_run": True,
            "dev_harness": "claude-b",
            "review_harness": "codex:/opt/bin/codex-b",
        },
    )
    assert disc["dev_harness"] == "claude-b"
    assert disc["dev_harness_family"] == "claude"
    assert disc["dev_harness_command"] == "claude-b"
    assert disc["review_harness"] == "codex:/opt/bin/codex-b"
    assert disc["review_harness_family"] == "codex"
    assert disc["review_harness_command"] == "/opt/bin/codex-b"

    waves = run_node(
        "bmad-epic-waves",
        "build_waves",
        {
            **disc,
            "repo_path": str(repo),
            "dry_run": True,
            "review_mode": "batch_end",
            "batch_review_providers": ["claude-b", "codex"],
            "graph_output": {
                "content": (
                    "COMPLEXITY: 99-1-alpha [standard] contrato novo\n"
                    "RISK_FLAGS: 99-1-alpha [none] sem risco\n"
                    "ANALYSIS: unica story\n"
                )
            },
        },
    )
    out = capsys.readouterr().out
    assert "cmd=claude-b" in out
    payload = waves["dot_payloads"]["99-1-alpha"]
    assert payload["dev_harness"] == "claude-b"
    assert payload["dev_harness_family"] == "claude"
    assert payload["dev_harness_command"] == "claude-b"
    assert payload["dev_provider"] == "claude_standard"
    assert payload["fix_provider"] == "claude_high_risk"
    assert payload["finish_provider"] == "claude_finish"
    assert payload["review_harness"] == "codex:/opt/bin/codex-b"
    assert payload["review_harness_family"] == "codex"
    assert payload["review_harness_command"] == "/opt/bin/codex-b"
    assert payload["review_provider"] == "codex_review"

    # Story-cycle init_policy resolves standalone wrapper too.
    cycle_init = run_node(
        "bmad-story-cycle",
        "init_policy",
        {
            "repo_path": str(repo),
            "dev_harness": "claude-b",
            "review_harness": "codex-work",
            "max_review_cycles": 0,
        },
    )
    assert cycle_init["dev_harness_family"] == "claude"
    assert cycle_init["dev_harness_command"] == "claude-b"
    assert cycle_init["review_harness_family"] == "codex"
    assert cycle_init["review_harness_command"] == "codex-work"

    # Create-story init_harness resolves wrapper too.
    create_init = run_node(
        "bmad-create-story",
        "init_harness",
        {"dev_harness": "claude-b"},
    )
    assert create_init == {
        "dev_harness": "claude-b",
        "dev_harness_family": "claude",
        "dev_harness_command": "claude-b",
        "dev_model": "claude-opus-5",
    }

    # Verify every llm.call node in bmad-story-cycle renders shell_command properly.
    cycle_spec = yaml.safe_load((WORKFLOWS / "bmad-story-cycle.yaml").read_text(encoding="utf-8"))
    for node in cycle_spec["nodes"]:
        if node.get("uses") != "llm.call":
            continue
        cmd_tpl = Template(node["with"]["shell_command"])
        rendered_cmd = cmd_tpl.render(state=payload)
        if node["name"] == "code_review":
            assert rendered_cmd == "/opt/bin/codex-b"
        else:
            assert rendered_cmd == "claude-b"


def test_tea_cli_dry_run_smoke_with_claude_b_harness(tmp_path: Path) -> None:
    repo = init_repo(tmp_path / "repo")
    ss_dir = repo / "_bmad-output/implementation-artifacts"
    ss_dir.mkdir(parents=True)
    (ss_dir / "sprint-status.yaml").write_text(
        "development_status:\n  epic-99: in-progress\n  99-1-alpha: ready-for-dev\n",
        encoding="utf-8",
    )
    (ss_dir / "99-1-alpha.md").write_text("# Story 99-1: Alpha\n", encoding="utf-8")

    payload = {
        "arg": "epic-99",
        "repo_path": str(repo),
        "dry_run": True,
        "deps": {},
        "dev_harness": "claude-b",
        "review_harness": "codex",
        "review_mode": "batch_end",
        "defer_tests": True,
    }
    # Pass explicit deps so CLI smoke test stays offline (no real LLM call).
    payload["deps"] = {"99-1-alpha": []}
    candidate = Path(sys.executable).with_name(
        "tea.exe" if sys.platform == "win32" else "tea"
    )
    tea_bin = (
        candidate
        if candidate.exists()
        else Path(shutil.which("tea") or (ROOT / ".venv/bin/tea"))
    )
    proc = subprocess.run(
        [
            str(tea_bin),
            "run",
            str(WORKFLOWS / "bmad-epic-waves.yaml"),
            "--input",
            json.dumps(payload),
        ],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        timeout=60,
    )
    combined = proc.stdout + "\n" + proc.stderr
    assert proc.returncode == 0, combined
    assert "dev_harness=claude-b" in combined
