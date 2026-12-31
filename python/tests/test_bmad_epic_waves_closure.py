"""One retrospective per run closes every epic that is really complete.

Marking an incomplete epic as ``done`` is the costly failure, so these tests
check that the decision comes from the status file and the run, never from the
text of the agent.
"""

from __future__ import annotations

import json
import subprocess
import textwrap
from pathlib import Path

import pytest
import yaml

from the_edge_agent import YAMLEngine
from the_edge_agent.bmad_epic_waves_closure import (
    compute_epic_closure,
    flip_epics_done,
    resolve_retro_document,
)

ROOT = Path(__file__).parents[2]
WORKFLOW = ROOT / "examples/workflows/bmad-epic-waves.yaml"
SNAPSHOT = Path(__file__).parent / "fixtures/bmad_epic_waves_single_epic_retro_prompt.json"
SPRINT = "impl/sprint-status.yaml"
RETRO = "impl/epics-1-11-retro.md"

STATUS = {
    "epic-1": "in-progress", "1-1-a": "done", "1-2-b": "done",
    "epic-11": "in-progress", "11-1-c": "done", "11-2-d": "review",
}

STATUS_TEXT = """\
# sprint board
last_updated: 2026-01-01
development_status:
  # first epic
  epic-1: in-progress  # started in May
  1-1-a: done
  1-2-b: done  # small one
  epic-11: in-progress
  11-1-c: done
  11-2-d: review
  epic-11-retrospective: optional
"""


def git(repo: Path, *args: str) -> str:
    return subprocess.run(
        ["git", *args], cwd=repo, capture_output=True, text=True, check=True
    ).stdout.strip()


def commit_file(repo: Path, name: str, content: str) -> None:
    path = repo / name
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content, encoding="utf-8")
    git(repo, "add", name)
    git(repo, "commit", "-m", f"add {name}")


@pytest.fixture
def repo(tmp_path: Path) -> Path:
    path = tmp_path / "repo"
    path.mkdir()
    git(path, "init", "-b", "main")
    git(path, "config", "user.name", "Test")
    git(path, "config", "user.email", "test@example.com")
    commit_file(path, SPRINT, STATUS_TEXT)
    return path


def workflow() -> dict:
    return yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))


def node(name: str) -> dict:
    return next(n for n in workflow()["nodes"] if n["name"] == name)


def run_node(name: str, state: dict):
    namespace: dict = {}
    exec("def node(state):\n" + textwrap.indent(node(name)["run"], "    "), namespace)
    return namespace["node"](state)


def statuses(repo: Path) -> dict:
    return yaml.safe_load((repo / SPRINT).read_text(encoding="utf-8"))["development_status"]


def fail_commits(repo: Path) -> None:
    hook = repo / ".git/hooks/pre-commit"
    hook.parent.mkdir(exist_ok=True)
    hook.write_text("#!/bin/sh\necho hook says no >&2\nexit 1\n")
    hook.chmod(0o755)


# ---------------------------------------------------------------------------
# compute_epic_closure
# ---------------------------------------------------------------------------


def test_closes_only_complete_epics_and_never_mixes_prefixes():
    c = compute_epic_closure(STATUS, ["1", "11"], unintegrated=(), suite_green=True)
    assert c.closed == ("epic-1",)
    assert c.pending == {"epic-11": ("11-2-d",)}


def test_red_suite_closes_nothing():
    c = compute_epic_closure(STATUS, ["1", "11"], unintegrated=(), suite_green=False)
    assert c.closed == ()
    assert c.pending == {"epic-1": (), "epic-11": ("11-2-d",)}


def test_unintegrated_done_story_keeps_epic_open():
    c = compute_epic_closure(STATUS, ["1"], unintegrated={"1-2-b"}, suite_green=True)
    assert c.closed == ()
    assert c.pending == {"epic-1": ("1-2-b",)}


def test_unintegrated_story_missing_from_the_file_keeps_epic_open():
    c = compute_epic_closure(STATUS, ["1"], unintegrated={"1-3-x", "11-9-y"}, suite_green=True)
    assert c.pending == {"epic-1": ("1-3-x",)}


def test_already_closed_epic_is_untouched():
    status = {**STATUS, "epic-1": "done", "epic-1-retrospective": "done"}
    c = compute_epic_closure(status, ["1"], unintegrated=(), suite_green=True)
    assert c.already_closed == ("epic-1",)
    assert c.closed == ()
    assert c.pending == {}


def test_done_epic_without_retrospective_still_closes():
    status = {**STATUS, "epic-1": "done", "epic-1-retrospective": "optional"}
    assert compute_epic_closure(status, ["1"], unintegrated=(), suite_green=True).closed == ("epic-1",)


def test_epic_without_stories_does_not_close():
    c = compute_epic_closure({"epic-7": "backlog"}, ["7"], unintegrated=(), suite_green=True)
    assert c.closed == ()
    assert c.pending == {"epic-7": ()}


@pytest.mark.parametrize("key", ["1-3b-late-story", "1-3", "1-3b", "1"])
def test_every_story_key_shape_counts(key):
    c = compute_epic_closure({**STATUS, key: "backlog"}, ["1"], unintegrated=(), suite_green=True)
    assert c.closed == ()
    assert c.pending == {"epic-1": (key,)}


def test_mapping_statuses_input_order_and_duplicates():
    status = {"2-1-a": {"status": "Done"}, "1-1-a": "done", "3-1-a": None}
    c = compute_epic_closure(status, ["2", "1", "2", "3"], unintegrated=(), suite_green=True)
    assert c.closed == ("epic-2", "epic-1")
    assert c.pending == {"epic-3": ("3-1-a",)}


# ---------------------------------------------------------------------------
# flip_epics_done
# ---------------------------------------------------------------------------


def test_flip_preserves_comments_and_adds_missing_retro_key(repo):
    head = git(repo, "rev-parse", "HEAD")
    (repo / "local.txt").write_text("operator change\n")
    git(repo, "add", "local.txt")

    flipped, error = flip_epics_done(repo, SPRINT, ["epic-1"], RETRO)

    assert (flipped, error) == (["epic-1"], "")
    text = (repo / SPRINT).read_text(encoding="utf-8")
    for comment in ("# sprint board", "# first epic", "# started in May", "# small one"):
        assert comment in text
    lines = text.splitlines()
    at = next(i for i, line in enumerate(lines) if line.startswith("  epic-1:"))
    assert lines[at + 1] == f"  epic-1-retrospective: done # {RETRO}"
    assert statuses(repo)["epic-1"] == statuses(repo)["epic-1-retrospective"] == "done"
    assert statuses(repo)["epic-11"] == "in-progress"
    assert statuses(repo)["epic-11-retrospective"] == "optional"
    assert git(repo, "rev-list", "--count", f"{head}..HEAD") == "1"
    assert git(repo, "diff", "--name-only", f"{head}..HEAD") == SPRINT
    assert git(repo, "status", "--porcelain") == "A  local.txt"


def test_flip_reuses_the_existing_retro_key_and_its_comment(repo):
    commit_file(repo, SPRINT, STATUS_TEXT.replace(": optional", ": optional  # after 11-2"))

    assert flip_epics_done(repo, SPRINT, ["epic-1", "epic-11"], RETRO) == (["epic-1", "epic-11"], "")

    text = (repo / SPRINT).read_text(encoding="utf-8")
    assert f"  epic-11-retrospective: done # {RETRO} | after 11-2\n" in text
    assert text.count("epic-11-retrospective:") == 1


def test_flip_restores_file_on_commit_failure(repo):
    fail_commits(repo)
    dirty = STATUS_TEXT + "  12-1-z: backlog\n"
    (repo / SPRINT).write_text(dirty, encoding="utf-8")
    head = git(repo, "rev-parse", "HEAD")

    flipped, error = flip_epics_done(repo, SPRINT, ["epic-1"], RETRO)

    assert flipped == []
    assert "hook says no" in error
    assert (repo / SPRINT).read_text(encoding="utf-8") == dirty
    assert git(repo, "rev-parse", "HEAD") == head
    assert git(repo, "diff", "--cached", "--name-only") == ""


def test_flip_commits_an_untracked_status_file_or_leaves_it_untracked(repo):
    git(repo, "rm", "-q", "--cached", SPRINT)
    git(repo, "commit", "-m", "untrack")
    fail_commits(repo)
    assert flip_epics_done(repo, SPRINT, ["epic-1"], RETRO)[0] == []
    assert git(repo, "status", "--porcelain") == "?? impl/"
    assert (repo / SPRINT).read_text(encoding="utf-8") == STATUS_TEXT

    (repo / ".git/hooks/pre-commit").unlink()
    assert flip_epics_done(repo, SPRINT, ["epic-1"], RETRO) == (["epic-1"], "")
    assert git(repo, "status", "--porcelain") == ""


def test_flip_refuses_a_change_outside_the_epic_keys(repo):
    text = STATUS_TEXT + "titles:\n  epic-1: Base\n"
    commit_file(repo, SPRINT, text)

    flipped, error = flip_epics_done(repo, SPRINT, ["epic-1"], RETRO)

    assert flipped == [] and error
    assert (repo / SPRINT).read_text(encoding="utf-8") == text


def test_flip_does_not_report_an_epic_that_is_not_in_the_file(repo):
    assert flip_epics_done(repo, SPRINT, ["epic-1", "epic-9"], RETRO) == (["epic-1"], "")
    assert "epic-9-retrospective" not in statuses(repo)
    flipped, error = flip_epics_done(repo, SPRINT, ["epic-9"], RETRO)
    assert flipped == [] and "epic-9" in error


# ---------------------------------------------------------------------------
# resolve_retro_document
# ---------------------------------------------------------------------------


def test_document_accepts_relative_and_absolute_paths_inside_the_repo(repo):
    commit_file(repo, RETRO, "# retro\n")
    assert resolve_retro_document(repo, f"ok\nRETRO_DONE: {RETRO}\n") == (RETRO, "")
    assert resolve_retro_document(repo, f"**RETRO_DONE:** `{repo / RETRO}`") == (RETRO, "")


def test_document_rejects_every_unproved_path(repo, tmp_path):
    (tmp_path / "outside.md").write_text("x")
    (repo / "impl/new.md").write_text("x")
    (repo / "impl/link.md").symlink_to(tmp_path / "outside.md")
    git(repo, "add", "impl/link.md")
    git(repo, "commit", "-m", "link")
    commit_file(repo, RETRO, "# retro\n")
    (repo / RETRO).write_text("# rewritten, never committed\n")

    for path in (
        "<path>", "../outside.md", str(tmp_path / "outside.md"), "impl/link.md",
        "impl/new.md", "impl", "impl/missing.md", RETRO,
    ):
        rel, reason = resolve_retro_document(repo, f"RETRO_DONE: {path}")
        assert rel == "" and reason, path
    assert resolve_retro_document(repo, "")[0] == ""


# ---------------------------------------------------------------------------
# workflow nodes
# ---------------------------------------------------------------------------


def verify_state(repo: Path, **extra) -> dict:
    return {
        "repo_path": str(repo), "sprint_status_path": SPRINT, "test_command": "true",
        "multi_epic": True, "epic_num": "", "epic_key": "epics-1-11",
        "epic_nums": ["1", "11"], "epic_keys": ["epic-1", "epic-11"],
        "candidates": [{"key": "1-2-b"}], "marked_done": ["1-2-b"], "merge_conflicts": [],
        **extra,
    }


def test_verify_epic_counts_stories_outside_the_run(repo):
    out = run_node("verify_epic", verify_state(repo))
    assert (out["done_count"], out["total_count"]) == (3, 4)
    assert out["all_done"] is False
    assert out["closed_epics"] == ["epic-1"]
    assert out["open_epics"] == {"epic-11": ["11-2-d"]}


@pytest.mark.parametrize("extra", [
    {"marked_done": []},
    {"merge_conflicts": ["1-2-b"]},
    {"test_command": "false"},
    {"test_command": ""},
])
def test_verify_epic_closes_nothing_without_proof(repo, extra):
    out = run_node("verify_epic", verify_state(repo, **extra))
    assert out["closed_epics"] == []
    assert "epic-1" in out["open_epics"]


@pytest.mark.parametrize("extra, expected", [
    ({"multi_epic": True, "closed_epics": ["epic-1"]}, True),
    ({"multi_epic": True, "closed_epics": [], "all_done": True}, False),
    ({"multi_epic": True, "closed_epics": ["epic-1"], "only_wave": 1}, False),
    ({"multi_epic": True, "closed_epics": ["epic-1"], "dry_run": True}, False),
    ({"multi_epic": True, "closed_epics": ["epic-1"], "run_retrospective": False}, False),
    ({"multi_epic": False, "all_done": True}, True),
    ({"multi_epic": False, "all_done": False}, False),
    ({"multi_epic": False, "all_done": True, "only_wave": 1}, False),
])
def test_decide_retro_matrix(extra, expected):
    assert run_node("decide_retro", extra)["_run_retro"] is expected


def close_state(repo: Path, content: str, **extra) -> dict:
    return {
        "repo_path": str(repo), "sprint_status_path": SPRINT, "multi_epic": True,
        "closed_epics": ["epic-1"], "retro_output": {"content": content}, **extra,
    }


def test_close_epics_without_document_flips_nothing(repo, capsys):
    out = run_node("close_epics", close_state(repo, "I closed epic-1 and epic-11."))
    assert out["epics_flipped"] == []
    assert (repo / SPRINT).read_text(encoding="utf-8") == STATUS_TEXT
    assert "RETRO_DONE" in capsys.readouterr().out


def test_close_epics_flips_only_the_computed_epics(repo):
    commit_file(repo, RETRO, "# retro\n")
    text = f"epic-11 is done too\nRETRO_DONE: {RETRO}"
    assert run_node("close_epics", close_state(repo, text))["epics_flipped"] == ["epic-1"]
    assert statuses(repo)["epic-11"] == "in-progress"


@pytest.mark.parametrize("extra", [{"flip_epic_status": False}, {"multi_epic": False}])
def test_close_epics_respects_the_flag_and_the_single_epic_path(repo, extra):
    commit_file(repo, RETRO, "# retro\n")
    out = run_node("close_epics", close_state(repo, f"RETRO_DONE: {RETRO}", **extra))
    assert out["epics_flipped"] == []
    assert (repo / SPRINT).read_text(encoding="utf-8") == STATUS_TEXT


def test_summary_prints_closed_and_open_epics(capsys):
    run_node("summary", {
        "multi_epic": True, "closed_epics": ["epic-1", "epic-2"], "epics_flipped": ["epic-1"],
        "open_epics": {"epic-11": ["11-2-d"], "epic-12": []},
    })
    out = capsys.readouterr().out
    assert "Épicos fechados: epic-1\n" in out
    assert "Épicos completos sem fechamento: epic-2\n" in out
    assert "epic-11: 11-2-d" in out
    assert "epic-12" in out


def test_edges_route_the_retrospective_through_close_epics():
    edges = workflow()["edges"]
    assert {"from": "retro_run", "to": "close_epics"} in edges
    assert {"from": "close_epics", "to": "summary"} in edges
    assert {"from": "retro_run", "to": "summary"} not in edges


# ---------------------------------------------------------------------------
# prompt
# ---------------------------------------------------------------------------


def render_prompt(state: dict) -> str:
    text = node("retro_run")["with"]["messages"][0]["content"]
    return YAMLEngine()._process_template(text, state)


def test_multi_epic_prompt_lists_closed_and_open():
    state = {
        **json.loads(SNAPSHOT.read_text(encoding="utf-8"))[0]["state"],
        "multi_epic": True, "epic_key": "epics-1-11", "flip_epic_status": True,
        "closed_epics": ["epic-1"], "open_epics": {"epic-11": ["11-2-d"]},
    }
    prompt = render_prompt(state)
    assert "epic-1`" in prompt and "epic-11" in prompt and "11-2-d" in prompt
    assert "RETRO_DONE: <path>" in prompt
    for flip in ("FLIP", "EPIC_FLIPPED", "epicFlipped", "development_status[", "chore(sprint)", "DOIS commits"):
        assert flip not in prompt


def test_single_epic_prompt_is_unchanged():
    for case in json.loads(SNAPSHOT.read_text(encoding="utf-8")):
        assert render_prompt(case["state"]) == case["prompt"]
