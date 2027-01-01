from __future__ import annotations

from pathlib import Path

import pytest

from the_edge_agent.bmad_epic_waves_policy import resolve_review_policy

from test_bmad_epic_waves_safety_nets import graph_state, init_repo, run_node


@pytest.mark.parametrize(
    ("state", "mode", "defer", "ignored"),
    [
        ({}, "batch_end", True, ()),
        ({"max_review_cycles": 3}, "per_story", False, ()),
        ({"max_review_cycles": 0}, "per_story", False, ()),
        ({"max_review_cycles": None}, "batch_end", True, ()),
        ({"review_handoff": "block"}, "per_story", False, ()),
        ({"review_mode": "per_story"}, "per_story", False, ()),
        ({"review_mode": "batch_end"}, "batch_end", True, ()),
        ({"review_mode": "batch_end", "max_review_cycles": 3}, "batch_end", True, ("max_review_cycles",)),
        ({"defer_tests": False}, "batch_end", False, ()),
        ({"review_mode": "per_story", "defer_tests": True}, "per_story", True, ()),
        # None conta como ausente; texto vazio também, como o YAML já tratava.
        ({"review_mode": None, "defer_tests": None, "review_handoff": None}, "batch_end", True, ()),
        ({"review_mode": "", "review_handoff": ""}, "batch_end", True, ()),
        ({"review_mode": " Batch_End ", "review_handoff": "manual"}, "batch_end", True, ("review_handoff",)),
    ],
)
def test_review_policy(state, mode, defer, ignored):
    p = resolve_review_policy(state)
    assert (p.review_mode, p.defer_tests, p.ignored_fields) == (mode, defer, ignored)
    assert p.reason


def test_invalid_review_mode_is_refused():
    with pytest.raises(ValueError, match="review_mode"):
        resolve_review_policy({"review_mode": "sometimes"})


def test_build_waves_defaults_to_review_at_the_end(tmp_path: Path, capsys) -> None:
    repo = init_repo(tmp_path / "repo")

    result = run_node("bmad-epic-waves", "build_waves", graph_state(repo, "DEPS: none"))

    assert (result["review_mode"], result["defer_tests"]) == ("batch_end", True)
    assert (result["review_cycles"], result["review_handoff"]) == (0, "manual")
    for payload in result["dot_payloads"].values():
        assert payload["defer_tests"] is True
        assert payload["test_command"] == ""
    out = capsys.readouterr().out
    assert f"review_mode=batch_end, defer_tests=True ({resolve_review_policy({}).reason})" in out


def test_build_waves_keeps_per_story_and_reports_it(tmp_path: Path, capsys) -> None:
    repo = init_repo(tmp_path / "repo")

    result = run_node(
        "bmad-epic-waves", "build_waves", graph_state(repo, "DEPS: none", max_review_cycles=2)
    )

    assert (result["review_mode"], result["defer_tests"]) == ("per_story", False)
    assert result["review_cycles"] == 2
    assert "review_mode=per_story, defer_tests=False" in capsys.readouterr().out


def test_build_waves_prints_the_ignored_fields(tmp_path: Path, capsys) -> None:
    repo = init_repo(tmp_path / "repo")

    run_node(
        "bmad-epic-waves",
        "build_waves",
        graph_state(repo, "DEPS: none", review_mode="batch_end", max_review_cycles=3, review_handoff="block"),
    )

    assert "ignorados em batch_end: max_review_cycles, review_handoff" in capsys.readouterr().out


@pytest.mark.parametrize("value, expected", [
    ("", True), ("  ", True), ("false", False), ("False", False), ("não", False), ("0", False),
    ("true", True), (0, False), (1, True),
])
def test_defer_tests_as_text(value, expected) -> None:
    assert resolve_review_policy({"defer_tests": value}).defer_tests is expected


def test_unknown_flag_text_is_an_error() -> None:
    with pytest.raises(ValueError, match="defer_tests"):
        resolve_review_policy({"defer_tests": "talvez"})


def test_build_waves_reads_the_integration_pass_as_text(tmp_path: Path) -> None:
    state = graph_state(init_repo(tmp_path / "repo"), "DEPS: none", batch_review_integration_pass="false")
    assert run_node("bmad-epic-waves", "build_waves", state)["batch_review_integration_pass"] is False
