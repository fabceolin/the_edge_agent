"""One retrospective per run closes every epic that is really complete.

Marking an incomplete epic as ``done`` is the costly failure, so these tests
check that the decision comes from the status file and the run, never from the
text of the agent.
"""

from __future__ import annotations

import json
import subprocess
import textwrap
from datetime import date
from pathlib import Path

import pytest
import yaml

from the_edge_agent import YAMLEngine
from the_edge_agent.bmad_epic_waves_closure import (
    compute_epic_closure,
    flip_epics_done,
    next_run_arg,
    resolve_retro_document,
    retro_document_path,
)

from test_bmad_epic_waves_integration_pass import Harness, make_report

ROOT = Path(__file__).parents[2]
WORKFLOW = ROOT / "examples/workflows/bmad-epic-waves.yaml"
SNAPSHOT = Path(__file__).parent / "fixtures/bmad_epic_waves_single_epic_retro_prompt.json"
SUMMARIES = Path(__file__).parent / "fixtures/bmad_epic_waves_summary_without_halt.json"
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
    halted = compute_epic_closure(
        STATUS, ["1", "11"], unintegrated=(), suite_green=True, review_halted=True
    )
    assert halted == c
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


@pytest.mark.parametrize("exc", [RuntimeError("boom"), KeyboardInterrupt()])
def test_flip_restores_the_file_on_any_exception(repo, monkeypatch, exc):
    import the_edge_agent.bmad_epic_waves_closure as mod

    real = mod._git

    def broken(where, *args):
        if args[0] == "commit":
            raise exc
        return real(where, *args)

    monkeypatch.setattr(mod, "_git", broken)
    if isinstance(exc, Exception):
        assert flip_epics_done(repo, SPRINT, ["epic-1"], RETRO) == ([], "boom")
    else:
        with pytest.raises(KeyboardInterrupt):
            flip_epics_done(repo, SPRINT, ["epic-1"], RETRO)
    assert (repo / SPRINT).read_text(encoding="utf-8") == STATUS_TEXT


@pytest.mark.parametrize("code, flipped", [(0, ["epic-1"]), (1, [])])
def test_flip_survives_hook_output_that_is_not_utf8(repo, code, flipped):
    fail_commits(repo)
    (repo / ".git/hooks/pre-commit").write_bytes(b"#!/bin/sh\nprintf '\\377\\376' >&2\nexit %d\n" % code)
    out, error = flip_epics_done(repo, SPRINT, ["epic-1"], RETRO)
    assert out == flipped
    assert bool(error) is (code == 1)
    assert statuses(repo)["epic-1"] == ("done" if code == 0 else "in-progress")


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


def test_document_rejects_the_status_file_and_paths_outside_the_artifacts(repo):
    commit_file(repo, RETRO, "# retro\n")
    commit_file(repo, "docs/retro.md", "# retro\n")

    def resolve(path, **kwargs):
        return resolve_retro_document(repo, f"RETRO_DONE: {path}", **kwargs)

    assert resolve("docs/retro.md") == ("docs/retro.md", "")
    assert resolve(RETRO, sprint_status_rel=SPRINT, artifacts_dir="impl") == (RETRO, "")
    for path in (SPRINT, "docs/retro.md"):
        rel, reason = resolve(path, sprint_status_rel=SPRINT, artifacts_dir="impl")
        assert rel == "" and reason
    assert resolve(SPRINT, sprint_status_rel=SPRINT)[0] == ""


def test_document_path_never_collides_with_an_existing_file(repo):
    today = date.today().isoformat()
    first = retro_document_path(repo, "impl", "epics-1-11")
    assert first == f"impl/epics-1-11-retro-{today}.md"
    (repo / first).write_text("x")
    second = retro_document_path(repo, "impl", "epics-1-11")
    assert second == f"impl/epics-1-11-retro-{today}-2.md"
    (repo / second).write_text("x")
    assert retro_document_path(repo, "impl", "epics-1-11").endswith("-3.md")


def test_next_run_arg_lists_numeric_epics_in_order():
    assert next_run_arg(["epic-11", "epic-1", "epic-11", "epic-td"]) == "1,11"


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


def after_verify(repo: Path, content: str = "", **extra) -> dict:
    """State that close_epics receives after verify_epic and the agent."""
    state = verify_state(repo, implementation_artifacts_dir="impl")
    state.update(run_node("verify_epic", state))
    return {**state, "retro_output": {"content": content}, **extra}


def edit_status(repo: Path, old: str, new: str, commit: bool = True) -> str:
    text = (repo / SPRINT).read_text(encoding="utf-8")
    assert old in text
    text = text.replace(old, new)
    if commit:
        commit_file(repo, SPRINT, text)
    else:
        (repo / SPRINT).write_text(text, encoding="utf-8")
    return text


def test_close_epics_without_document_flips_nothing(repo, capsys):
    out = run_node("close_epics", after_verify(repo, "I closed epic-1 and epic-11."))
    assert out["epics_flipped"] == []
    assert (repo / SPRINT).read_text(encoding="utf-8") == STATUS_TEXT
    printed = capsys.readouterr().out
    assert "RETRO_DONE" in printed
    assert '"1,11"' in printed


def test_close_epics_flips_only_the_computed_epics(repo):
    commit_file(repo, RETRO, "# retro\n")
    text = f"epic-11 is done too\nRETRO_DONE: {RETRO}"
    assert run_node("close_epics", after_verify(repo, text))["epics_flipped"] == ["epic-1"]
    assert statuses(repo)["epic-11"] == "in-progress"


@pytest.mark.parametrize("extra", [{"flip_epic_status": False}, {"multi_epic": False}])
def test_close_epics_respects_the_flag_and_the_single_epic_path(repo, extra):
    commit_file(repo, RETRO, "# retro\n")
    out = run_node("close_epics", after_verify(repo, f"RETRO_DONE: {RETRO}", **extra))
    assert out["epics_flipped"] == []
    assert (repo / SPRINT).read_text(encoding="utf-8") == STATUS_TEXT


def test_close_epics_reports_the_next_run_after_a_failed_flip(repo, capsys):
    commit_file(repo, RETRO, "# retro\n")
    state = after_verify(repo, f"RETRO_DONE: {RETRO}")
    fail_commits(repo)
    assert run_node("close_epics", state)["epics_flipped"] == []
    printed = capsys.readouterr().out
    assert "hook says no" in printed and '"1,11"' in printed


# The two sequences that the review reproduced.


def test_halted_final_review_closes_no_epic(repo, capsys):
    halt = "integration pass has open findings only on stories outside this review: 1-2-b"
    commit_file(repo, SPRINT, STATUS_TEXT.replace("11-2-d: review", "11-2-d: done"))
    state = verify_state(repo, batch_review_result={
        "ran": True, "halt_reason": halt,
        "integration_findings": [{"severity": "CRITICAL", "story_key": "1-2-b"}],
    })
    out = run_node("verify_epic", state)
    assert out["closed_epics"] == []
    assert out["open_epics"] == {"epic-1": [], "epic-11": []}
    assert out["all_done"] is False
    assert halt in capsys.readouterr().out
    state.update(out)
    assert run_node("decide_retro", state)["_run_retro"] is False
    assert run_node("summary", state)["final_status"] == "incomplete"
    assert f"Fechamento não realizado: review final interrompido: {halt}" in capsys.readouterr().out


@pytest.mark.parametrize("review", [{}, {"ran": False}, {"ran": True, "halt_reason": ""}])
def test_review_without_a_halt_does_not_block_closure(repo, review):
    out = run_node("verify_epic", verify_state(repo, batch_review_result=review))
    assert out["closed_epics"] == ["epic-1"]


def test_halted_review_keeps_the_single_epic_result(repo):
    out = run_node("verify_epic", verify_state(
        repo, multi_epic=False, epic_num="1", epic_key="epic-1", epic_nums=[],
        batch_review_result={"ran": True, "halt_reason": "x"},
    ))
    assert out["all_done"] is True


def test_story_added_after_the_closure_blocks_the_flip(repo, capsys):
    state = after_verify(repo, f"RETRO_DONE: {RETRO}")
    assert state["closed_epics"] == ["epic-1"]
    commit_file(repo, RETRO, "# retro\n")
    text = edit_status(repo, "  1-2-b: done", "  1-3-late: backlog\n  1-2-b: done")
    head = git(repo, "rev-parse", "HEAD")

    out = run_node("close_epics", state)

    assert out["epics_flipped"] == []
    assert (repo / SPRINT).read_text(encoding="utf-8") == text
    assert git(repo, "rev-parse", "HEAD") == head
    printed = capsys.readouterr().out
    assert printed.index("1-3-late: ausente -> backlog") < printed.index("confira ou reverta") < printed.index('"1,11"')
    run_node("summary", {**state, **out})
    assert "1-3-late: ausente -> backlog" in capsys.readouterr().out


def test_changed_status_asks_for_a_check_without_a_numeric_epic(repo, capsys):
    commit_file(repo, SPRINT, "development_status:\n  epic-td: in-progress\n  td-1-a: done\n")
    state = after_verify(
        repo, f"RETRO_DONE: {RETRO}", epic_nums=["td"], closed_epics=["epic-td"], open_epics={},
    )
    edit_status(repo, "td-1-a: done", "td-1-a: review")
    out = run_node("close_epics", state)
    assert out["epics_flipped"] == []
    printed = capsys.readouterr().out
    assert "td-1-a: done -> review" in printed
    assert "use arg" not in printed
    for text in (printed, out["closure_note"]):
        assert f"confira ou reverta em {SPRINT}" in text


@pytest.mark.parametrize("commit", [True, False])
@pytest.mark.parametrize("old, new, message", [
    ("epic-11: in-progress", "epic-11: done", "epic-11: in-progress -> done"),
    ("11-2-d: review", "11-2-d: done", "11-2-d: review -> done"),
    ("epic-1: in-progress", "epic-1: done", "epic-1: in-progress -> done"),
    ("epic-11-retrospective: optional", "epic-11-retrospective: done",
     "epic-11-retrospective: optional -> done"),
    ("  1-1-a: done\n", "", "1-1-a: done -> ausente"),
])
def test_agent_edit_of_a_run_status_blocks_every_flip(repo, capsys, old, new, message, commit):
    state = after_verify(repo, f"RETRO_DONE: {RETRO}")
    commit_file(repo, RETRO, "# retro\n")
    text = edit_status(repo, old, new, commit)
    assert run_node("close_epics", state)["epics_flipped"] == []
    assert (repo / SPRINT).read_text(encoding="utf-8") == text
    assert message in capsys.readouterr().out


def test_parallel_change_of_another_epic_does_not_block(repo):
    commit_file(repo, SPRINT, STATUS_TEXT + "  epic-12: in-progress\n  12-1-z: review\n")
    state = after_verify(repo, f"RETRO_DONE: {RETRO}")
    commit_file(repo, RETRO, "# retro\n")
    edit_status(repo, "epic-12: in-progress\n  12-1-z: review", "epic-12: done\n  12-1-z: done\n  12-2-y: done")
    assert run_node("close_epics", state)["epics_flipped"] == ["epic-1"]
    assert statuses(repo)["epic-12"] == "done"


@pytest.mark.parametrize("extra", [{"retro_output": {}}, {"flip_epic_status": False}])
def test_status_check_prints_even_when_nothing_would_flip(repo, capsys, extra):
    commit_file(repo, RETRO, "# retro\n")
    state = after_verify(repo, f"RETRO_DONE: {RETRO}", **extra)
    edit_status(repo, "11-2-d: review", "11-2-d: done")
    assert run_node("close_epics", state)["epics_flipped"] == []
    assert "11-2-d: review -> done" in capsys.readouterr().out


@pytest.mark.parametrize("broken", ["delete", "invalid", "no snapshot"])
def test_status_check_fails_closed(repo, broken):
    commit_file(repo, RETRO, "# retro\n")
    state = after_verify(repo, f"RETRO_DONE: {RETRO}")
    if broken == "delete":
        (repo / SPRINT).unlink()
    elif broken == "invalid":
        (repo / SPRINT).write_text("a: [", encoding="utf-8")
    else:
        state.pop("closure_inputs")
    out = run_node("close_epics", state)
    assert out["epics_flipped"] == [] and out["closure_note"]


def test_already_closed_epic_with_an_open_story_prints_a_warning(repo, capsys):
    text = edit_status(repo, "epic-11: in-progress", "epic-11: done")
    text = edit_status(repo, "epic-11-retrospective: optional", "epic-11-retrospective: done")
    out = run_node("verify_epic", verify_state(repo))
    assert "epic-11" not in out["closed_epics"] and "epic-11" not in out["open_epics"]
    printed = capsys.readouterr().out
    assert "epic-11 já está fechado, mas tem stories que não estão done: 11-2-d" in printed
    assert (repo / SPRINT).read_text(encoding="utf-8") == text


def test_retro_document_path_reaches_the_prompt(repo):
    state = after_verify(repo)
    state.update(run_node("decide_retro", state))
    path = state["retro_document_path"]
    assert path == f"impl/epics-1-11-retro-{date.today().isoformat()}.md"
    assert f"`{path}`" in render_prompt(state)


@pytest.mark.parametrize("review", [{"ran": True}, {}])
def test_summary_gives_the_next_run_for_pending_reviews(capsys, review):
    run_node("summary", {
        "multi_epic": True, "marked_review": ["11-2-d"], "batch_review_result": review,
        "open_epics": {"epic-11": ["11-2-d"], "epic-1": ["1-2-b"]},
    })
    assert '"1,11"' in capsys.readouterr().out
    run_node("summary", {"multi_epic": False, "marked_review": ["1-2-b"], "batch_review_result": review})
    assert "próxima execução" not in capsys.readouterr().out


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


COMMAND = "/usr/bin/python3 -m the_edge_agent.bmad_epic_waves_batch_review --stories 1-1-a,1-2-b"


def halted_summary(capsys, multi: bool, **review) -> str:
    state = {
        "marked_review": ["1-2-b"], "batch_review_report_path": "/out/report.md",
        "batch_review_result": {"ran": True, "halt_reason": "pass failed", "rerun_command": COMMAND, **review},
    }
    if multi:
        state |= {
            "multi_epic": True, "closed_epics": [], "open_epics": {"epic-1": ["1-2-b"], "epic-11": []},
            "closure_note": "review final interrompido: pass failed",
        }
    run_node("summary", state)
    return capsys.readouterr().out


@pytest.mark.parametrize("multi", [True, False])
def test_summary_after_a_halt_repeats_the_review_and_does_not_ask_for_done(capsys, multi):
    out = halted_summary(capsys, multi)
    assert "pass failed" in out
    assert "/out/report.md" in out
    assert f"\n{COMMAND}\n" in out
    assert "flippe para 'done'" not in out
    assert "Não grave 'done' à mão" in out
    if multi:
        assert out.count('"1,11"') == 1
        assert out.index(COMMAND) < out.index("termina sem interrupção") < out.index('"1,11"')
    else:
        assert "use arg" not in out


@pytest.mark.parametrize("multi", [True, False])
def test_summary_after_a_halt_without_a_command_points_to_the_report(capsys, multi):
    out = halted_summary(capsys, multi, rerun_command="")
    assert '"Repetir o Review"' in out and "/out/report.md" in out
    assert "flippe para 'done'" not in out


def test_summary_after_a_halt_without_pending_stories_still_gives_the_steps(capsys):
    run_node("summary", {"batch_review_result": {"ran": True, "halt_reason": "x", "rerun_command": COMMAND}})
    assert COMMAND in capsys.readouterr().out


def test_summary_after_a_halt_asks_to_fill_a_redacted_value(capsys):
    assert "[REDACTED]" not in halted_summary(capsys, True)
    out = halted_summary(capsys, True, rerun_command=COMMAND + " --test-command 'T=[REDACTED] x'")
    assert "Preencha o valor" in out


@pytest.mark.parametrize("multi", [True, False])
def test_summary_after_a_review_with_pending_stories_repeats_the_review(capsys, multi):
    out = halted_summary(capsys, multi, halt_reason="")
    assert "(status 'review'): 1-2-b" in out and "/out/report.md" in out
    assert f"\n{COMMAND}\n" in out
    assert "flippe para 'done'" not in out
    assert "Não grave 'done' à mão" in out
    assert "sem interrupção" not in out
    assert out.index(COMMAND) < out.index("termina sem stories pendentes")
    assert out.count('"1,11"') == (1 if multi else 0)


def test_summary_without_a_halt_is_unchanged(capsys):
    for case in json.loads(SUMMARIES.read_text(encoding="utf-8")):
        run_node("summary", case["state"])
        assert capsys.readouterr().out == case["output"]


@pytest.mark.parametrize("where", ["integration", "batch", "fix after a red suite"])
def test_every_halt_leaves_a_rerun_command(tmp_path, where):
    h = Harness(tmp_path)
    options = {}

    def dirty(rnd, key):
        (h.repo / "alpha.py").write_text("A = 999\n", encoding="utf-8")
        return make_report([(key, "APPROVED", 0, 0, 0, "ok")])

    if where == "integration":
        h.integration = lambda rnd, spec: (1, "", "429")
    elif where == "batch":
        h.batch = dirty
    else:
        options = {"defer_tests": True, "test_command": "false"}
        h.fix = lambda *args: (1, "", "agent died")
    summary = h.run(**options)
    assert summary["halt_reason"]
    assert summary["promoted_done"] == []
    assert "the_edge_agent.bmad_epic_waves_batch_review" in summary["rerun_command"]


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


# ---------------------------------------------------------------------------
# A refused closure, and a document of another run
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("extra, final", [
    ({"epics_flipped": ["epic-1", "epic-11"]}, "completed"),
    ({"epics_flipped": ["epic-1"]}, "incomplete"),
    ({"epics_flipped": [], "closure_note": "sem documento"}, "incomplete"),
    ({"epics_flipped": [], "flip_epic_status": False}, "completed"),
    ({"epics_flipped": [], "_run_retro": False}, "completed"),
])
def test_summary_is_complete_only_when_the_epics_closed(capsys, extra, final):
    state = {"multi_epic": True, "all_done": True, "_run_retro": True,
             "closed_epics": ["epic-1", "epic-11"], **extra}
    assert run_node("summary", state)["final_status"] == final
    assert ("ÉPICO CONCLUÍDO" in capsys.readouterr().out) is (final == "completed")


@pytest.mark.parametrize("name, accepted", [
    ("epics-1-11-retro-2027-01-01.md", True),
    ("epics-1-11-retro.md", True),
    ("epics-1-11-12-retro-2027-01-01.md", False),
    ("epic-1-retro.md", False),
    ("1-1-a.md", False),
])
def test_old_document_must_be_the_retrospective_of_these_epics(repo, name, accepted):
    commit_file(repo, f"impl/{name}", "# x\n")
    since = git(repo, "rev-parse", "HEAD")
    rel, reason = resolve_retro_document(
        repo, f"RETRO_DONE: impl/{name}", epic_key="epics-1-11", since=since)
    assert bool(rel) is accepted and bool(reason) is not accepted


def test_new_document_can_have_another_name_but_not_be_a_story(repo):
    since = git(repo, "rev-parse", "HEAD")
    for name, accepted in (("impl/geral-retro.md", True), ("impl/1-1-a.md", False)):
        commit_file(repo, name, "# x\n")
        rel, _ = resolve_retro_document(repo, f"RETRO_DONE: {name}", epic_key="epics-1-11", since=since)
        assert bool(rel) is accepted


def test_empty_document_is_refused(repo):
    commit_file(repo, RETRO, "\n")
    assert resolve_retro_document(repo, f"RETRO_DONE: {RETRO}")[0] == ""


def test_story_file_as_document_closes_no_epic(repo):
    commit_file(repo, "impl/1-1-a.md", "# story\n")
    state = after_verify(repo)
    state.update(run_node("decide_retro", state))
    assert state["retro_base_head"] == git(repo, "rev-parse", "HEAD")
    state["retro_output"] = {"content": "RETRO_DONE: impl/1-1-a.md"}
    assert run_node("close_epics", state)["epics_flipped"] == []
    assert statuses(repo)["epic-1"] == "in-progress"
