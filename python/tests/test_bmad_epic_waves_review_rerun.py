"""Tests for repeating the end-of-epic review from the module CLI."""

from __future__ import annotations

import json
import shlex
from pathlib import Path

import pytest

from the_edge_agent import bmad_epic_waves_batch_review as mod
from the_edge_agent.bmad_epic_waves_batch_review import BatchReviewConfig, ProviderSpec

from test_bmad_epic_waves_batch_review import commit_file, git, make_report, run_node
from test_bmad_epic_waves_integration_pass import (
    A,
    ALL_OK,
    B,
    C,
    SHORT,
    Harness,
    _dry_run_state,
    approve,
    finding,
    report,
)

META = "batch-review-run.json"


@pytest.fixture
def h(tmp_path: Path, monkeypatch) -> Harness:
    harness = Harness(tmp_path)
    monkeypatch.setattr(
        mod,
        "default_review_runner",
        lambda spec, prompt, repo, batch_id, attempt, round_dir=None: harness.review(
            spec, prompt, repo, batch_id, attempt
        ),
    )
    monkeypatch.setattr(
        mod,
        "default_fix_runner",
        lambda harness_name, model, prompt, repo, timeout, command="": harness.fix(
            harness_name, model, prompt, repo, timeout
        ),
    )
    return harness


def read_meta(out: Path) -> dict:
    return json.loads((out / META).read_text(encoding="utf-8"))


def write_meta(h: Harness, **overrides) -> dict:
    meta = {
        "base_head": h.base,
        "story_keys": [A, B, C],
        "integration_open": [],
        "integration_pending": False,
        **overrides,
    }
    h.out.mkdir(parents=True, exist_ok=True)
    (h.out / META).write_text(json.dumps(meta), encoding="utf-8")
    return meta


def cli(h: Harness, *extra: str, stories: str = A, out: bool = True) -> int:
    argv = ["--repo", str(h.repo), "--stories", stories, "--providers", "claude"]
    argv += ["--max-stories", "1", "--max-rounds", "1"]
    argv += ["--output-dir", str(h.out)] if out else []
    return mod.main([*argv, *extra])


@pytest.fixture
def captured(monkeypatch) -> list[BatchReviewConfig]:
    """Record the config of each CLI run, and still run the review."""
    seen: list[BatchReviewConfig] = []
    real = mod.execute_batch_review

    def spy(cfg, **kw):
        seen.append(cfg)
        return real(cfg, **kw)

    monkeypatch.setattr(mod, "execute_batch_review", spy)
    return seen


def rerun_args(report_path: str) -> list[str]:
    text = Path(report_path).read_text(encoding="utf-8")
    command = text.split("```bash\n", 1)[1].split("\n```", 1)[0]
    argv = shlex.split(command)
    assert Path(argv[0]).is_absolute()
    assert argv[1:3] == ["-m", "the_edge_agent.bmad_epic_waves_batch_review"]
    return argv[3:]


# ---------------------------------------------------------------------------
# Output directory
# ---------------------------------------------------------------------------


def test_default_output_dir_is_outside_the_worktree_status(h: Harness, tmp_path: Path) -> None:
    out = mod.default_review_output_dir(h.repo, "epic-111", h.base)
    assert out == h.repo / ".git/tea-epic-waves/batch-review/epic-111" / h.base[:12]
    assert not out.exists()
    out.mkdir(parents=True)
    (out / "x.md").write_text("x", encoding="utf-8")
    assert git(h.repo, "status", "--porcelain") == ""
    # A linked worktree shares the directory of the main repository.
    git(h.repo, "worktree", "add", str(tmp_path / "wt"), "-b", "other")
    assert mod.default_review_output_dir(tmp_path / "wt", "epic-111", h.base) == out


@pytest.mark.parametrize("key", ["../../../etc", "..", "a/b", "/abs", "a\\b", ""])
def test_epic_key_cannot_leave_the_output_root(h: Harness, key: str) -> None:
    root = h.repo / ".git/tea-epic-waves/batch-review"
    out = mod.default_review_output_dir(h.repo, key, h.base)
    assert ".." not in out.parts
    assert out.parent.parent == root


def test_default_output_dir_needs_a_base_and_a_repository(h: Harness, tmp_path: Path) -> None:
    with pytest.raises(ValueError, match="base"):
        mod.default_review_output_dir(h.repo, "epic-111", "")
    plain = tmp_path / "plain"
    plain.mkdir()
    with pytest.raises(ValueError, match="plain"):
        mod.default_review_output_dir(plain, "epic-111", h.base)


def test_run_without_output_dir_uses_the_default_when_the_base_is_known(h: Harness) -> None:
    summary = h.run(output_dir="")
    out = mod.default_review_output_dir(h.repo, "epic-111", h.base)
    assert Path(summary["report_path"]).parent == out


# ---------------------------------------------------------------------------
# Metadata
# ---------------------------------------------------------------------------


def test_run_persists_metadata(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding(A, B)), "")
    h.run(max_rounds=1, run_base_head=h.base[:10])
    meta = read_meta(h.out)
    assert set(meta) == {"base_head", "story_keys", "integration_open", "integration_pending"}
    assert meta["base_head"] == h.base
    assert meta["story_keys"] == [A, B, C]
    assert [f["title"] for f in meta["integration_open"]] == ["Schema divergente"]
    assert meta["integration_open"][0]["involved_keys"] == [A, B]
    assert meta["integration_pending"] is True


def test_clean_run_leaves_nothing_pending(h: Harness) -> None:
    h.run()
    meta = read_meta(h.out)
    assert (meta["integration_open"], meta["integration_pending"]) == ([], False)


@pytest.mark.parametrize("case", ["failed", "rejected", "no_base"])
def test_pass_without_a_clean_report_is_pending(h: Harness, case: str) -> None:
    if case == "failed":
        h.integration = lambda rnd, spec: (1, "", "429")
    elif case == "rejected":
        h.integration = lambda rnd, spec: (0, report({**ALL_OK, B: "BLOCKED"}), "")
    h.run(max_rounds=1, **({"run_base_head": ""} if case == "no_base" else {}))
    meta = read_meta(h.out)
    assert (meta["integration_open"], meta["integration_pending"]) == ([], True)


def test_fix_commit_that_no_pass_reviewed_is_pending(h: Harness) -> None:
    h.batch = lambda rnd, key: (
        make_report([(SHORT[key], "CHANGES_REQUESTED", 0, 1, 0, "x")]) if key == A else approve(key)
    )
    h.fix_path = "_bmad-output/implementation-artifacts/sprint-status.yaml"
    summary = h.run()
    assert "modified" in summary["halt_reason"]
    assert summary["integration"]["ok"] is True
    assert read_meta(h.out)["integration_pending"] is True


@pytest.mark.parametrize("keys, pending", [([A, B, C], True), ([A], False)])
def test_death_during_the_promotion_keeps_a_due_pass_pending(
    h: Harness, monkeypatch, keys: list[str], pending: bool
) -> None:
    def die(*args, **kwargs):
        raise KeyboardInterrupt

    monkeypatch.setattr(mod, "promote_approved_stories", die)
    with pytest.raises(KeyboardInterrupt):
        h.run(story_keys=keys)
    meta = read_meta(h.out)
    assert meta["story_keys"] == keys
    assert meta["integration_pending"] is pending


def test_failed_rerun_keeps_the_open_findings(h: Harness) -> None:
    old = write_meta(h, integration_open=[{"title": "antigo"}], integration_pending=True)
    h.integration = lambda rnd, spec: (1, "", "429")
    h.run(story_keys=[A], integration_force=True)
    assert read_meta(h.out) == old


def test_metadata_of_another_base_is_replaced_with_a_warning(h: Harness, capsys) -> None:
    write_meta(h, base_head="0" * 40, story_keys=["9-1-old"], integration_pending=True)
    h.run()
    assert read_meta(h.out)["story_keys"] == [A, B, C]
    assert "0" * 40 in capsys.readouterr().err


# ---------------------------------------------------------------------------
# Rerun command
# ---------------------------------------------------------------------------


def test_report_prints_a_parseable_rerun_command(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding(A, B)), "")
    summary = h.run(max_rounds=1)
    args = mod.build_cli_parser().parse_args(rerun_args(summary["report_path"]))
    assert args.stories.split(",") == [A, B]
    assert args.base_head == h.base
    assert Path(args.output_dir) == h.out
    assert Path(args.repo) == h.repo


def test_report_has_no_rerun_command_when_nothing_is_pending(h: Harness) -> None:
    summary = h.run()
    assert summary["pending_review"] == []
    assert mod.__name__ not in Path(summary["report_path"]).read_text(encoding="utf-8")


def test_rerun_command_restores_the_options(h: Harness, captured) -> None:
    h.integration = lambda rnd, spec: (1, "", "429")
    options = dict(
        providers=[
            ProviderSpec("claude", "claude-x", workers=2, effort="max", timeout=99, command="claude-b"),
            ProviderSpec("codex", "gpt-y", sandbox="read-only"),
        ],
        fallback_providers=[ProviderSpec("agy", "gemini-z", timeout=77)],
        fix_harness="claude",
        fix_command="/opt/my fix",
        fix_model="fix-model",
        fix_timeout=11,
        test_timeout=22,
        max_parallel=3,
        max_rounds=1,
        auto_fix=False,
        defer_tests=True,
        test_command="make test ARGS='a b'",
        communication_language="English (US)",
        extra_rules="- Sem PII.\n- timeout=5",
        target_branch="trunk",
    )
    first = h.run(**options)
    mod.main(rerun_args(first["report_path"]))
    for name, value in options.items():
        assert getattr(captured[0], name) == value, name
    assert captured[0].integration_force is True
    assert captured[0].integration_pass is True


def test_rerun_command_carries_the_disabled_pass_and_no_promote(h: Harness) -> None:
    summary = h.run(integration_pass=False, promote_approved=False)
    args = mod.build_cli_parser().parse_args(rerun_args(summary["report_path"]))
    assert args.no_integration_pass is True
    assert args.no_promote is True


@pytest.mark.parametrize(
    "command, secret",
    [
        ("DB_PASSWORD=hunter2 make test", "hunter2"),
        ("API_KEY='hun ter2' make test", "ter2"),
        ("DB_PASS=a'hunter2' make test", "hunter2"),
        ("make test --token hunter2", "hunter2"),
        ("DATABASE_URL=postgres://u:hunter2@h/db make test", "hunter2"),
        ("curl -H 'Authorization: Bearer hunter2' && make test", "hunter2"),
    ],
)
def test_rerun_command_has_no_secret_and_must_be_completed(
    h: Harness, capsys, command: str, secret: str
) -> None:
    text = mod.render_rerun_command(
        BatchReviewConfig(repo_path=str(h.repo), story_keys=[A], test_command=command), h.out, [A]
    )
    assert secret not in text
    assert "make test" in text
    assert mod.main(shlex.split(text)[3:]) == 2
    assert "REDACTED" in capsys.readouterr().err
    assert h.batches == []


def test_reference_to_a_variable_is_not_a_secret(h: Harness) -> None:
    text = mod.render_rerun_command(
        BatchReviewConfig(repo_path=str(h.repo), story_keys=[A], test_command="API_KEY=$KEY make test"),
        h.out,
        [A],
    )
    assert "API_KEY=$KEY make test" in text


# ---------------------------------------------------------------------------
# CLI
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    "state", [{"integration_open": [{"title": "x"}]}, {"integration_pending": True}]
)
def test_cli_forces_pass_while_integration_findings_are_open(h: Harness, captured, state) -> None:
    write_meta(h, **state)
    assert cli(h) == 0
    cfg = captured[0]
    assert cfg.integration_force is True
    assert cfg.integration_story_keys == [A, B, C]
    assert cfg.run_base_head == h.base
    assert len(h.passes) == 1
    # The rerun closed the pass, and the list of the run did not shrink.
    assert read_meta(h.out) == {
        "base_head": h.base,
        "story_keys": [A, B, C],
        "integration_open": [],
        "integration_pending": False,
    }


def test_cli_does_not_force_a_settled_pass(h: Harness, captured) -> None:
    write_meta(h)
    assert cli(h) == 0
    assert captured[0].integration_pass is True
    assert captured[0].integration_force is False
    assert h.passes == []


def test_cli_without_base_or_metadata_warns_and_still_promotes(h: Harness, capsys) -> None:
    assert cli(h, stories=f"{A},{B}") == 0
    assert h.passes == []
    assert "integration pass" in capsys.readouterr().err
    assert (h.status()[A], h.status()[B]) == ("done", "done")


def test_pending_pass_without_any_base_promotes_nothing(h: Harness) -> None:
    write_meta(h, base_head="", integration_pending=True)
    assert cli(h) == 1
    assert h.status()[A] == "review"


@pytest.mark.parametrize(
    "content",
    [
        "{not json",
        "[]",
        "{}",
        b"\xff\xfe",
        {"base_head": 1},
        {"story_keys": "abc"},
        {"story_keys": [1]},
        {"integration_open": ["x"]},
        {"integration_pending": "false"},
    ],
)
def test_corrupt_metadata_is_an_error(h: Harness, capsys, content) -> None:
    write_meta(h, **(content if isinstance(content, dict) else {}))
    path = h.out / META
    if not isinstance(content, dict):
        path.write_bytes(content if isinstance(content, bytes) else content.encode())
    before = path.read_bytes()
    assert cli(h) == 2
    assert str(path) in capsys.readouterr().err
    assert h.batches == []
    assert h.status()[A] == "review"
    assert path.read_bytes() == before


def test_corrupt_metadata_stops_the_workflow_run_too(h: Harness) -> None:
    write_meta(h, integration_pending=None)
    with pytest.raises(ValueError, match=META):
        h.run()
    assert h.batches == []


def test_cli_rejects_a_base_that_differs_from_the_metadata(h: Harness, capsys) -> None:
    write_meta(h)
    other = git(h.repo, "rev-parse", "HEAD")
    assert cli(h, "--base-head", other) == 2
    err = capsys.readouterr().err
    assert h.base in err and other in err
    assert h.batches == []
    # Another spelling of the same commit is not a difference.
    assert cli(h, "--base-head", h.base[:9]) == 0


def test_cli_rejects_an_unknown_base(h: Harness, capsys) -> None:
    assert cli(h, "--base-head", "nope", out=False) == 2
    assert "nope" in capsys.readouterr().err
    assert h.batches == []


def test_cli_with_the_pass_off_warns_and_keeps_it_pending(h: Harness, capsys) -> None:
    open_findings = [{"title": "x"}]
    write_meta(h, integration_open=open_findings, integration_pending=True)
    assert cli(h, "--no-integration-pass") == 0
    assert h.passes == []
    assert "integration pass" in capsys.readouterr().err
    meta = read_meta(h.out)
    assert (meta["integration_open"], meta["integration_pending"]) == (open_findings, True)


@pytest.mark.parametrize("epic_key", ["epic-111", "epics-111-112", "epics-all"])
def test_cli_with_only_a_base_finds_the_run_of_the_workflow(
    h: Harness, captured, epic_key: str
) -> None:
    h.out = mod.default_review_output_dir(h.repo, epic_key, h.base)
    write_meta(h, integration_pending=True)
    assert cli(h, "--base-head", h.base, out=False) == 0
    assert Path(captured[0].output_dir) == h.out
    assert captured[0].integration_force is True


def test_cli_with_only_a_base_and_two_matching_runs_is_an_error(h: Harness, capsys) -> None:
    dirs = [mod.default_review_output_dir(h.repo, k, h.base) for k in ("epic-111", "epics-all")]
    for h.out in dirs:
        write_meta(h)
    assert cli(h, "--base-head", h.base, out=False) == 2
    err = capsys.readouterr().err
    assert all(str(d) in err for d in dirs)
    assert "--output-dir" in err


def test_cli_with_only_a_base_and_no_run_uses_the_epic_of_the_stories(h: Harness, captured) -> None:
    assert cli(h, "--base-head", h.base, out=False) == 0
    expected = mod.default_review_output_dir(h.repo, "epic-111", h.base)
    assert Path(captured[0].output_dir) == expected
    assert (expected / META).is_file()


def test_halted_epic_is_closed_by_the_printed_command(h: Harness) -> None:
    """End to end: finding, manual fix, printed command, clean pass, promotion."""
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding(A, B)), "")
    first = h.run(max_rounds=1, output_dir="")
    commit_file(h.repo, "beta.py", "B = 2\n", "fix by hand")
    h.integration = lambda rnd, spec: (0, report(ALL_OK), "")
    assert mod.main(rerun_args(first["report_path"])) == 0
    assert len(h.passes) == 2
    assert (h.status()[A], h.status()[B], h.status()[C]) == ("done", "done", "done")


# ---------------------------------------------------------------------------
# Workflow
# ---------------------------------------------------------------------------


def test_dry_run_plans_the_default_directory_and_does_not_create_it(h: Harness) -> None:
    result = run_node("bmad-epic-waves", "build_waves", _dry_run_state(h.repo))
    expected = mod.default_review_output_dir(h.repo, "epic-111", result["run_base_head"])
    assert Path(result["batch_review_output_dir"]) == expected
    assert not (h.repo / ".git/tea-epic-waves").exists()


def test_explicit_output_dir_wins_in_the_workflow(h: Harness) -> None:
    state = _dry_run_state(h.repo, batch_review_output_dir="reports")
    result = run_node("bmad-epic-waves", "build_waves", state)
    assert Path(result["batch_review_output_dir"]) == h.repo / "reports"


def test_build_waves_does_not_delete_previous_reports(h: Harness, tmp_path: Path) -> None:
    state = _dry_run_state(
        h.repo,
        dry_run=False,
        worktree_base=str(tmp_path / "wt"),
        receipts_dir=str(tmp_path / "receipts"),
    )
    planned = run_node("bmad-epic-waves", "build_waves", {**state, "dry_run": True})
    old_report = Path(planned["batch_review_output_dir"]) / "batch-review-report.md"
    old_report.parent.mkdir(parents=True)
    old_report.write_text("old", encoding="utf-8")
    result = run_node("bmad-epic-waves", "build_waves", state)
    assert result["worktrees"]
    assert old_report.read_text(encoding="utf-8") == "old"


def test_batch_review_node_does_not_write_reports_with_the_receipts(
    tmp_path: Path, monkeypatch
) -> None:
    seen: list[BatchReviewConfig] = []
    monkeypatch.setattr(mod, "execute_batch_review", lambda cfg, **kw: seen.append(cfg) or {})
    state = {"repo_path": str(tmp_path), "review_mode": "batch_end", "marked_review": [A]}
    run_node("bmad-epic-waves", "batch_review", {**state, "receipts_dir": str(tmp_path / "r")})
    assert seen[0].output_dir == ""
