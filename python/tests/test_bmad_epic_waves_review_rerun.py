"""Tests for repeating the end-of-epic review from the module CLI."""

from __future__ import annotations

import contextlib
import io
import json
import os
import re
import shlex
import shutil
import tempfile
from pathlib import Path

import pytest
from hypothesis import HealthCheck, example, given, settings
from hypothesis import strategies as st

from the_edge_agent import bmad_epic_waves_batch_review as mod
from the_edge_agent.bmad_epic_waves_batch_review import BatchReviewConfig, ProviderSpec

from test_bmad_epic_waves_batch_review import commit_file, git, make_report, run_node
from test_bmad_epic_waves_integration_pass import (
    SS,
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
        "integration_head": "",
        **overrides,
    }
    # A pass covers the whole run, unless a test says otherwise.
    meta.setdefault("integration_base", meta["base_head"])
    meta.setdefault("integration_covered", meta["story_keys"] if meta["integration_head"] else [])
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
    assert set(meta) == {
        "base_head", "story_keys", "integration_open", "integration_pending", "integration_head",
        "integration_covered", "integration_base",
    }
    assert meta["integration_base"] == h.base
    assert meta["integration_covered"] == [A, B, C]
    assert meta["integration_head"] == git(h.repo, "rev-parse", "HEAD~1")  # before the promotion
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
    fix = h.fix

    def leaves_a_dirty_file(*args):
        result = fix(*args)
        (h.repo / "leftover.py").write_text("x", encoding="utf-8")
        return result

    h.fix = leaves_a_dirty_file
    summary = h.run()
    assert "uncommitted" in summary["halt_reason"]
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


def test_settled_metadata_of_another_base_is_replaced_with_a_warning(h: Harness, capsys) -> None:
    write_meta(h, base_head="0" * 40, story_keys=["9-1-old"])
    summary = h.run()
    assert read_meta(h.out)["story_keys"] == [A, B, C]
    assert Path(summary["report_path"]).parent == h.out
    assert "0" * 40 in capsys.readouterr().err


@pytest.mark.parametrize(
    "state", [{"integration_open": [{"title": "x"}]}, {"integration_pending": True}]
)
def test_pending_metadata_of_another_base_is_left_untouched(h: Harness, capsys, state) -> None:
    write_meta(h, base_head="0" * 40, story_keys=["9-1-old"], **state)
    before = (h.out / META).read_bytes()
    h.integration = lambda rnd, spec: (1, "", "429")
    summary = h.run(max_rounds=1)
    effective = h.out / h.base[:12]
    assert (h.out / META).read_bytes() == before
    assert read_meta(effective)["story_keys"] == [A, B, C]
    assert Path(summary["report_path"]).parent == effective
    assert Path(summary["summary_path"]).parent == effective
    err = capsys.readouterr().err
    assert str(effective) in err and "0" * 40 in err
    args = mod.build_cli_parser().parse_args(rerun_args(summary["report_path"]))
    assert Path(args.output_dir) == effective
    # The next review of the new run continues it, and the first run stays pending.
    h.integration = lambda rnd, spec: (0, report(ALL_OK), "")
    assert mod.main(rerun_args(summary["report_path"])) == 0
    assert len(h.passes) == 2
    assert (h.out / META).read_bytes() == before


def test_run_in_a_subdirectory_is_found_after_the_other_run_settles(h: Harness) -> None:
    write_meta(h, base_head="0" * 40, story_keys=["9-1-old"], integration_pending=True)
    h.integration = lambda rnd, spec: (1, "", "429")
    h.run(max_rounds=1)
    write_meta(h, base_head="0" * 40, story_keys=["9-1-old"])
    h.integration = lambda rnd, spec: (0, report(ALL_OK), "")
    h.passes.clear()
    summary = h.run(story_keys=[A])
    # Also without integration_story_keys, the pass covers the whole recorded run.
    assert all(k in h.passes[0][2] for k in (A, B, C))
    assert Path(summary["report_path"]).parent == h.out / h.base[:12]


def test_old_command_keeps_its_verdict_after_a_second_run_in_the_same_directory(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding(A, B)), "")
    h.run(max_rounds=1)
    second_base = git(h.repo, "rev-parse", "HEAD")
    commit_file(h.repo, "delta.py", "D = 1\n", "second run")
    h.run(story_keys=[C], run_base_head=second_base, max_rounds=1)
    h.passes.clear()
    # The second run inherited the first one, so both hold A: the CLI does not choose.
    assert cli(h) == 2
    assert cli(h, "--base-head", h.base) == 1
    assert len(h.passes) == 1
    assert h.status()[A] == "review"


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
        ("PASS=hunter2 make test", "hunter2"),
        ("OPENAI_KEY=hunter2 make test", "hunter2"),
        ("MYSQL_PWD=hunter2 make test", "hunter2"),
        ("curl -su admin:hunter2 http://h; curl -u admin:hunter2 http://h && make test", "-u admin:hunter2"),
        ("curl -H 'Cookie: sessionid=hunter2' http://h && make test", "hunter2"),
        ("git clone https://hunter2hunter2@h/x && make test", "hunter2"),
        ("echo glpat-hunter2hunter2hunter2 && make test", "hunter2"),
        ("echo gho_hunter2hunter2hunter2 && make test", "hunter2"),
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


@pytest.mark.parametrize("option", ["fix_command", "providers", "fallback_providers"])
def test_rerun_command_redacts_the_agent_commands(h: Harness, capsys, option: str) -> None:
    command = "env ANTHROPIC_API_KEY=hunter2 claude"
    value = command if option == "fix_command" else [mod.ProviderSpec("claude", "m", command=command)]
    text = mod.render_rerun_command(
        BatchReviewConfig(repo_path=str(h.repo), story_keys=[A], **{option: value}), h.out, [A]
    )
    assert "hunter2" not in text
    assert mod.main(shlex.split(text)[3:]) == 2
    assert "REDACTED" in capsys.readouterr().err


@pytest.mark.parametrize("command", [
    'curl -H "Authorization: Bearer $TOKEN" http://h',
    "docker run -u 1000:1000 app pytest",
    "curl -u $USER:$PW http://h",
    "PWD=/x make test",
])
def test_ordinary_command_is_not_redacted(command: str) -> None:
    assert mod._redact_secrets(command) == command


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
        "integration_head": git(h.repo, "rev-parse", "HEAD~1"),
        "integration_covered": [A, B, C],
        "integration_base": h.base,
        "base_head": h.base,
        "story_keys": [A, B, C],
        "integration_open": [],
        "integration_pending": False,
    }


def head(h: Harness) -> str:
    return git(h.repo, "rev-parse", "HEAD")


def test_cli_does_not_force_a_settled_pass(h: Harness, captured) -> None:
    write_meta(h, integration_head=head(h))
    assert cli(h) == 0
    assert captured[0].integration_pass is True
    assert captured[0].integration_force is False
    assert h.passes == []


def test_manual_commit_after_a_clean_pass_forces_a_new_one(h: Harness, captured) -> None:
    write_meta(h, integration_head=head(h))
    commit_file(h.repo, "beta.py", "B = 2\n", "manual change to another story")
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding(A, B)), "")
    assert cli(h) == 1
    assert captured[0].integration_force is True
    assert len(h.passes) == 1
    assert h.status()[A] == "review"


def test_sprint_status_commit_after_a_clean_pass_does_not_force_a_new_one(h: Harness) -> None:
    write_meta(h, integration_head=head(h))
    commit_file(h.repo, SS, (h.repo / SS).read_text() + "# touched\n", "chore(sprint)")
    assert cli(h) == 0
    assert h.passes == []


@pytest.mark.parametrize("case", ["missing", "not_ancestor"])
def test_rewritten_history_forces_the_pass(h: Harness, case: str) -> None:
    old_head = "1" * 40
    if case == "not_ancestor":
        old_head = commit_file(h.repo, "x.py", "X = 1\n", "dropped")
        git(h.repo, "reset", "--hard", "HEAD~1")
    write_meta(h, integration_head=old_head)
    assert cli(h) == 0
    assert len(h.passes) == 1


def test_run_of_one_story_never_forces_the_pass(h: Harness) -> None:
    write_meta(h, story_keys=[A], integration_head=head(h))
    commit_file(h.repo, "alpha.py", "A = 2\n", "manual change")
    assert cli(h) == 0
    assert h.passes == []


def _one_fix(h: Harness):
    return lambda rnd, key: (
        make_report([(SHORT[key], "CHANGES_REQUESTED", 0, 1, 0, "x")]) if rnd == 1 else approve(key)
    )


def test_fix_commit_in_a_one_batch_rerun_makes_the_pass_due(h: Harness) -> None:
    write_meta(h, integration_head=head(h))
    h.batch = _one_fix(h)
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding(A, B)), "")
    assert cli(h, "--max-rounds", "2") == 1
    assert [rnd for rnd, _, _ in h.passes] == [2]
    assert h.status()[A] == "review"


def test_fix_commit_in_a_run_whose_pass_was_never_due_does_not_start_one(h: Harness) -> None:
    h.batch = lambda rnd, key: make_report(
        [(SHORT[k], "CHANGES_REQUESTED" if rnd == 1 else "APPROVED", 0, 2 - rnd, 0, "x") for k in h.keys]
    )
    summary = h.run(max_stories_per_batch=4)
    assert len(summary["fix_commits"]) == 1
    assert h.passes == []
    assert summary["promoted_done"] == [A, B, C]


def test_disabled_pass_over_changed_code_warns_and_becomes_pending(h: Harness, capsys) -> None:
    write_meta(h, integration_head=head(h))
    commit_file(h.repo, "beta.py", "B = 2\n", "manual change")
    assert cli(h, "--no-integration-pass") == 0
    assert "integration pass" in capsys.readouterr().err
    assert read_meta(h.out)["integration_pending"] is True


@pytest.mark.parametrize("extra", [(), ("--base-head",)])
def test_cli_finds_the_pending_run_in_the_default_root(h: Harness, captured, extra) -> None:
    h.out = mod.default_review_output_dir(h.repo, "epics-all", h.base)
    write_meta(h, integration_pending=True)
    assert cli(h, *extra, *([h.base] if extra else []), out=False) == 0
    cfg = captured[0]
    assert (Path(cfg.output_dir), cfg.run_base_head) == (h.out, h.base)
    assert cfg.integration_story_keys == [A, B, C]
    assert len(h.passes) == 1


def test_cli_rejects_another_base_for_a_run_in_the_default_root(h: Harness, capsys) -> None:
    h.out = mod.default_review_output_dir(h.repo, "epics-all", h.base)
    write_meta(h, integration_pending=True)
    other = git(h.repo, "rev-parse", "HEAD~1")
    assert cli(h, "--base-head", other, out=False) == 2
    err = capsys.readouterr().err
    assert h.base in err and other in err
    assert h.status()[A] == "review"


def test_cli_with_several_runs_in_the_default_root_does_not_choose(h: Harness, capsys) -> None:
    dirs = [mod.default_review_output_dir(h.repo, "epic-111", b) for b in (h.base, head(h))]
    for h.out, base in zip(dirs, (h.base, head(h))):
        write_meta(h, base_head=base)
    assert cli(h, out=False) == 2
    err = capsys.readouterr().err
    assert all(str(d) in err for d in dirs) and "--output-dir" in err
    assert h.batches == []


def test_corrupt_file_in_the_default_root_is_an_error(h: Harness, capsys) -> None:
    path = mod.default_review_output_dir(h.repo, "epic-9", h.base) / META
    path.parent.mkdir(parents=True)
    path.write_text("{", encoding="utf-8")
    assert cli(h, out=False) == 2
    assert str(path) in capsys.readouterr().err
    assert h.batches == []


@pytest.mark.parametrize("out", [True, False])
@pytest.mark.parametrize("stories, runs", [(A, False), (f"{A},{B}", True)])
def test_cli_warns_when_no_recorded_run_is_found(
    h: Harness, capsys, out: bool, stories: str, runs: bool
) -> None:
    h.integration = lambda rnd, spec: (0, report({A: "APPROVED", B: "APPROVED"}), "")
    assert cli(h, "--base-head", h.base, stories=stories, out=out) == 0
    err = capsys.readouterr().err
    assert "no recorded run" in err
    assert ("will not run" in err) is not runs
    assert len(h.passes) == int(runs)


def test_cli_without_base_or_metadata_warns_and_still_promotes(h: Harness, capsys) -> None:
    assert cli(h, stories=f"{A},{B}") == 0
    assert h.passes == []
    assert "integration pass" in capsys.readouterr().err
    assert (h.status()[A], h.status()[B]) == ("done", "done")


def test_pending_pass_without_any_base_promotes_nothing(h: Harness, capsys) -> None:
    write_meta(h, base_head="", integration_pending=True)
    assert cli(h) == 1
    assert h.status()[A] == "review"
    # A base is enough: the user does not have to delete the record.
    assert "--base-head" in capsys.readouterr().err
    assert cli(h, "--base-head", h.base) == 0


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
        {"integration_head": None},
        {"integration_covered": None},
        {"integration_covered": [1]},
        {"integration_base": None},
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


@pytest.mark.parametrize("own", [True, False])
def test_corrupt_record_halts_the_workflow_run(h: Harness, own: bool) -> None:
    out = mod.default_review_output_dir(h.repo, "epic-111" if own else "epic-9", h.base)
    out.mkdir(parents=True)
    (out / META).write_text("{", encoding="utf-8")
    summary = h.run(output_dir="", defer_tests=True, test_command="touch suite-ran")
    assert str(out / META) in summary["halt_reason"]
    assert summary["promoted_done"] == []
    assert summary["pending_review"] == [A, B, C]
    assert (out / META).read_text(encoding="utf-8") == "{"
    assert str(out / META) in Path(summary["report_path"]).read_text(encoding="utf-8")
    assert h.batches == [] and not (h.repo / "suite-ran").exists()
    # The user removes the file, and the review runs.
    (out / META).unlink()
    assert h.run(output_dir="")["promoted_done"] == [A, B, C]


def test_cli_rejects_a_base_that_differs_from_the_metadata(h: Harness, capsys) -> None:
    write_meta(h)
    other = git(h.repo, "rev-parse", "HEAD")
    assert cli(h, "--base-head", other) == 2
    err = capsys.readouterr().err
    assert h.base in err and other in err
    assert err.strip().endswith(mod.DELETE_RECORD_ACTION)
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


# ---------------------------------------------------------------------------
# Runs that share a directory, and stories outside the recorded run
# ---------------------------------------------------------------------------


def _held_by_batch(*keys: str):
    return lambda rnd, key: (
        make_report([(SHORT[key], "CHANGES_REQUESTED", 0, 1, 0, "x")])
        if key in keys
        else approve(key)
    )


def _pass_over(*keys: str, findings: tuple = ()):
    return lambda rnd, spec: (0, report(dict.fromkeys(keys, "APPROVED"), *findings), "")


def test_open_finding_in_a_subdirectory_is_found_through_the_parent(h: Harness, capsys) -> None:
    h.integration = lambda rnd, spec: (1, "", "429")
    h.run(story_keys=[A, B], max_rounds=1)
    second_base = head(h)
    commit_file(h.repo, "delta.py", "D = 1\n", "second run")
    h.integration = _pass_over(A, C, findings=(finding(A, C),))
    second = h.run(story_keys=[C, A], run_base_head=second_base, max_rounds=1)
    assert Path(second["report_path"]).parent == h.out / second_base[:12]
    h.integration = _pass_over(A, B, C)
    assert cli(h, "--base-head", h.base, stories=B) == 0
    assert read_meta(h.out)["integration_pending"] is False
    assert read_meta(h.out / second_base[:12])["integration_pending"] is True

    # The second run inherited the first one, so both hold every story.
    h.passes.clear()
    h.integration = _pass_over(A, B, C, findings=(finding(A, C),))
    for story in (A, C):
        capsys.readouterr()
        assert cli(h, stories=story) == 2
        listed = capsys.readouterr().err.strip().rsplit(": ", 1)[1].split(", ")
        assert set(listed) == {str(h.out), str(h.out / second_base[:12])}
        for base in (h.base, second_base):
            assert cli(h, "--base-head", base, stories=story) == 1
            assert h.status()[story] == "review"
    assert h.passes


def test_run_only_in_a_subdirectory_is_found_through_the_parent(h: Harness, captured) -> None:
    write_meta(h, story_keys=[A, B], integration_head=head(h))
    parent, h.out = h.out, h.out / "abc"
    write_meta(h, base_head=git(h.repo, "rev-parse", "HEAD~1"), story_keys=[B, C], integration_pending=True)
    child, h.out = h.out, parent
    h.integration = _pass_over(B, C, findings=(finding(B, C),))
    assert cli(h, stories=C) == 1
    assert Path(captured[0].output_dir) == child
    assert len(h.passes) == 1


def test_corrupt_file_in_a_subdirectory_is_an_error(h: Harness, capsys) -> None:
    write_meta(h)
    path = h.out / "abc" / META
    path.parent.mkdir()
    path.write_text("{", encoding="utf-8")
    assert cli(h) == 2
    assert str(path) in capsys.readouterr().err
    assert h.batches == []


@pytest.mark.parametrize("recorded", [[A, B], [A]])
@pytest.mark.parametrize("workflow", [True, False])
def test_story_outside_the_recorded_run_makes_the_pass_due(
    h: Harness, recorded: list[str], workflow: bool
) -> None:
    covered = recorded if len(recorded) > 1 else []
    write_meta(h, story_keys=recorded, integration_head=head(h) if covered else "")
    h.integration = _pass_over(*recorded, C, findings=(finding(C),))
    if workflow:
        h.run(story_keys=[C], max_rounds=1)
    else:
        assert cli(h, stories=C) == 1
    assert len(h.passes) == 1
    assert h.status()[C] == "review"
    h.integration = _pass_over(*recorded, C)
    commit_file(h.repo, "gamma.py", "C = 2\n", "fix")
    assert cli(h, stories=C) == 0
    assert read_meta(h.out)["integration_covered"] == [*recorded, C]


def test_request_with_one_story_outside_the_recorded_run_makes_the_pass_due(h: Harness) -> None:
    write_meta(h, story_keys=[A, B], integration_head=head(h))
    assert cli(h, "--max-stories", "4", stories=f"{B},{C}") == 1  # the fake batch knows one story
    assert len(h.passes) == 1


def test_disabled_pass_over_an_outside_story_becomes_pending(h: Harness, capsys) -> None:
    write_meta(h, story_keys=[A, B], integration_head=head(h))
    assert cli(h, "--no-integration-pass", stories=C) == 0
    assert "integration pass" in capsys.readouterr().err
    assert read_meta(h.out)["integration_pending"] is True


def test_story_of_a_replaced_record_does_not_skip_the_pass(h: Harness) -> None:
    h.batch = _held_by_batch(B)
    h.integration = _pass_over(A, B)
    h.run(story_keys=[A, B], max_rounds=1)
    second_base = head(h)
    commit_file(h.repo, "gamma.py", "C = 2\n", "second run")
    h.batch = lambda rnd, key: approve(key)
    h.run(story_keys=[C], run_base_head=second_base, max_rounds=1)
    assert read_meta(h.out)["story_keys"] == [C]
    commit_file(h.repo, "beta.py", "B = 2\n", "fix of B")
    h.passes.clear()
    h.integration = _pass_over(B, C, findings=(finding(B),))
    assert cli(h, stories=B) == 1
    assert len(h.passes) == 1
    assert h.status()[B] == "review"


@pytest.mark.parametrize("workflow", [True, False])
def test_changed_file_with_a_name_that_is_not_utf8_makes_the_pass_due(
    h: Harness, workflow: bool
) -> None:
    write_meta(h, integration_head=head(h))
    try:
        Path(os.fsdecode(os.fsencode(h.repo) + b"/caf\xe9.py")).write_text("X = 1\n")
    except OSError:
        pytest.skip("the file system accepts only UTF-8 names")
    git(h.repo, "add", "caf*.py")
    git(h.repo, "commit", "-m", "latin-1 name")
    if workflow:
        assert h.run(story_keys=[A], max_rounds=1)["promoted_done"] == [A]
    else:
        assert cli(h) == 0
    assert len(h.passes) == 1


def test_git_failure_in_the_check_makes_the_pass_due(h: Harness, monkeypatch) -> None:
    meta = write_meta(h, integration_head="1" * 40)
    monkeypatch.setattr(mod, "is_ancestor", lambda *a: True)
    assert mod.integration_pass_is_due(h.repo, meta, SS, [A]) is True


# ---------------------------------------------------------------------------
# A run inherits the pending runs that share its stories
# ---------------------------------------------------------------------------


def record(h: Harness, name: str, base: str, **overrides) -> Path:
    """Write the record of another run in the default root."""
    out, h.out = h.out, mod.default_review_output_dir(h.repo, name, base)
    try:
        write_meta(h, base_head=base, **overrides)
        return h.out / META
    finally:
        h.out = out


@pytest.mark.parametrize("new_commit", [True, False])
@pytest.mark.parametrize("explicit", [True, False])
@pytest.mark.parametrize("stories", [[A], [A, B]])
def test_second_workflow_run_inherits_the_open_finding(
    h: Harness, capsys, stories: list[str], explicit: bool, new_commit: bool
) -> None:
    out = str(h.out) if explicit else ""
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding(A, B)), "")
    first = h.run(max_rounds=1, output_dir=out)
    first_record = Path(first["report_path"]).with_name(META)
    before = first_record.read_bytes()
    second_base = head(h)
    if new_commit:
        commit_file(h.repo, "alpha.py", "A = 2\n", "second workflow run")

    h.passes.clear()
    h.batch = lambda rnd, key: approve(*stories)
    options = dict(
        story_keys=stories, run_base_head=second_base, output_dir=out, max_rounds=1,
        max_stories_per_batch=4,
    )
    second = h.run(**options)
    assert second["promoted_done"] == []
    prompt = h.passes[0][2]
    assert f"{h.base[:12]}..{head(h)[:12]}" in prompt
    assert all(k in prompt for k in (A, B, C))
    assert "Schema divergente" in prompt
    meta = read_meta(Path(second["report_path"]).parent)
    assert (meta["base_head"], meta["integration_base"]) == (second_base, h.base)
    assert meta["story_keys"] == [A, B, C]

    commit_file(h.repo, "beta.py", "B = 2\n", "fix")
    h.integration = _pass_over(A, B, C)
    assert mod.main(rerun_args(second["report_path"])) == 0
    assert {h.status()[k] for k in stories} == {"done"}
    assert first_record.read_bytes() == before


def test_run_inherits_two_pending_runs_together(h: Harness) -> None:
    second_base = head(h)
    one = [{"title": "Rota duplicada", "involved_keys": [A, C]}]
    record(h, "epic-1", h.base, story_keys=[A, C], integration_open=one)
    commit_file(h.repo, "x.py", "X = 1\n", "x")
    two = [{"title": "Migration fora de ordem"}]
    record(h, "epic-2", second_base, story_keys=[A, B], integration_open=two)
    record(h, "epic-3", second_base, story_keys=[B], integration_pending=True)  # no shared story

    def interrupt(rnd, spec):
        raise KeyboardInterrupt

    # The state is on the disk before any review: a crash does not lose it.
    h.batch = interrupt
    options = dict(story_keys=[A], run_base_head=head(h), max_rounds=1)
    with pytest.raises(KeyboardInterrupt):
        h.run(**options)
    meta = read_meta(h.out)
    assert meta["story_keys"] == [A, C, B]
    assert meta["integration_open"] == one + two
    assert meta["integration_pending"] is True
    assert meta["integration_base"] == h.base

    # The pass of the first attempt ended before the crash, so its report is reused.
    h.batch = lambda rnd, key: approve(key)
    assert h.run(**options)["promoted_done"] == [A]
    prompt = h.passes[0][2]
    assert "Rota duplicada" in prompt and "Migration fora de ordem" in prompt
    assert f"{h.base[:12]}.." in prompt


@pytest.mark.parametrize("case", ["missing", "empty", "diverged"])
def test_inherited_base_outside_the_history_fails_closed(h: Harness, case: str) -> None:
    base = {"missing": "1" * 40, "empty": ""}.get(case)
    if case == "diverged":
        git(h.repo, "switch", "-c", "side", h.base)
        base = commit_file(h.repo, "side.py", "S = 1\n", "side")
        git(h.repo, "switch", "main")
    path = record(h, "epic-1", base or "e" * 40, story_keys=[A, B], integration_pending=True)
    if not base:
        path.write_text(path.read_text().replace("e" * 40, ""), encoding="utf-8")
    summary = h.run(story_keys=[A], max_rounds=1)
    assert summary["halt_reason"].startswith("integration pass")
    assert str(path.parent) in summary["halt_reason"]
    assert summary["promoted_done"] == []
    assert read_meta(h.out)["integration_pending"] is True


def test_disabled_pass_warns_and_keeps_the_inherited_state(h: Harness, capsys) -> None:
    path = record(h, "epic-1", h.base, story_keys=[A, B], integration_open=[{"title": "x"}])
    summary = h.run(story_keys=[A], integration_pass=False)
    assert summary["promoted_done"] == [A]
    assert str(path.parent) in capsys.readouterr().err
    meta = read_meta(h.out)
    assert (meta["integration_open"], meta["integration_pending"]) == ([{"title": "x"}], True)


@pytest.mark.parametrize("extra", [(), ("--base-head",)])
def test_cli_with_a_new_directory_inherits_the_default_root(h: Harness, extra) -> None:
    record(h, "epic-1", h.base, story_keys=[A, B], integration_pending=True)
    h.integration = _pass_over(A, B, findings=(finding(A, B),))
    assert cli(h, *extra, *([h.base] if extra else [])) == 1
    assert len(h.passes) == 1
    assert h.status()[A] == "review"


def test_run_in_a_subdirectory_inherits_the_parent(h: Harness) -> None:
    write_meta(h, story_keys=[A, B], integration_pending=True)
    parent, h.out = h.out, h.out / "abc"
    write_meta(h, base_head=git(h.repo, "rev-parse", "HEAD~1"), story_keys=[A])
    h.integration = _pass_over(A, B, findings=(finding(A, B),))
    assert cli(h) == 1
    assert len(h.passes) == 1
    assert read_meta(parent)["integration_pending"] is True


def test_pending_run_does_not_hold_a_story_after_a_clean_pass(h: Harness) -> None:
    """The old record stays pending forever, but each new pass can still settle a story."""
    path = record(h, "epic-1", h.base, integration_pending=True)
    for story in (A, B):
        h.integration = _pass_over(A, B, C)
        assert h.run(story_keys=[story])["promoted_done"] == [story]
    assert json.loads(path.read_text(encoding="utf-8"))["integration_pending"] is True


# ---------------------------------------------------------------------------
# A halt on a base or on a record tells the user which file to delete
# ---------------------------------------------------------------------------

STALE = "1" * 40


def assert_halt(h: Harness, summary: dict, *named: Path | str, absent: tuple = ()) -> None:
    """The halt names these texts, ends with the action, and reviews and promotes nothing."""
    reason = summary["halt_reason"]
    assert reason.startswith("integration pass")
    assert all(str(text) in reason for text in named), reason
    assert not any(str(text) in reason for text in absent), reason
    assert reason.endswith(mod.DELETE_RECORD_ACTION)
    assert reason in Path(summary["report_path"]).read_text(encoding="utf-8")
    assert json.loads(Path(summary["summary_path"]).read_text(encoding="utf-8"))["halt_reason"] == reason
    assert summary["promoted_done"] == []
    assert (h.batches, h.passes, h.fix_prompts) == ([], [], [])


def test_halt_names_only_the_stale_record(h: Harness, capsys) -> None:
    healthy = record(h, "epic-1", h.base, story_keys=[A, B], integration_pending=True)
    stale = record(h, "epic-2", STALE, story_keys=[A, C], integration_pending=True)
    summary = h.run(defer_tests=True, test_command="touch suite-ran")
    assert_halt(h, summary, stale, STALE, "not a commit", absent=(healthy.parent, h.out))
    assert summary["halt_reason"] in capsys.readouterr().err
    assert not (h.repo / "suite-ran").exists()
    stale.unlink()
    assert h.run()["promoted_done"] == [A, B, C]


def test_halt_names_the_stale_record_of_the_run_itself(h: Harness) -> None:
    git(h.repo, "switch", "-c", "side", h.base)
    side = commit_file(h.repo, "side.py", "S = 1\n", "side")
    git(h.repo, "switch", "main")
    healthy = record(h, "epic-1", h.base, story_keys=[A, B], integration_pending=True)
    write_meta(h, integration_base=side, integration_pending=True)
    own = h.out / META
    assert_halt(h, h.run(), own, side, "not an ancestor", absent=(healthy.parent, "--base-head"))
    own.unlink()
    assert h.run()["promoted_done"] == [A, B, C]


@pytest.mark.parametrize("own", [True, False])
def test_halt_on_unrelated_bases_names_both(h: Harness, own: bool) -> None:
    main = head(h)
    git(h.repo, "switch", "-c", "side", h.base)
    side = commit_file(h.repo, "side.py", "S = 1\n", "side")
    git(h.repo, "switch", "main")
    git(h.repo, "merge", "--no-ff", "--no-edit", "side")
    one = record(h, "epic-1", side, story_keys=[A, B], integration_pending=True)
    if own:
        write_meta(h, base_head=main, integration_pending=True)
        summary, two = h.run(run_base_head=main), h.out / META
    else:
        two = record(h, "epic-2", main, story_keys=[A, C], integration_pending=True)
        summary = h.run()
    assert_halt(h, summary, one, side, two, main, "unrelated", absent=("--base-head",))
    one.unlink()
    assert h.run(run_base_head=main if own else h.base)["promoted_done"] == [A, B, C]


def test_halt_on_a_bad_base_of_the_user_says_so(h: Harness, capsys) -> None:
    """The first run still runs its batches. Its record then holds the bad base."""
    git(h.repo, "switch", "-c", "side", h.base)
    side = commit_file(h.repo, "side.py", "S = 1\n", "side")
    git(h.repo, "switch", "main")
    assert cli(h, "--base-head", side, stories=f"{A},{B}") == 1
    assert len(h.batches) == 2 and h.passes == []
    summary = json.loads((h.out / "batch-review-summary.json").read_text(encoding="utf-8"))
    reason = summary["halt_reason"]
    assert reason.startswith("integration pass") and reason.endswith(mod.DELETE_RECORD_ACTION)
    assert "--base-head" in reason and side in reason and "not an ancestor" in reason
    assert f"correct the option and delete {h.out / META}" in reason
    assert reason in capsys.readouterr().err
    assert summary["promoted_done"] == []
    # The correct option alone is not enough: the record holds the bad base.
    assert cli(h, "--base-head", h.base, stories=f"{A},{B}") == 2
    assert mod.DELETE_RECORD_ACTION in capsys.readouterr().err
    (h.out / META).unlink()
    h.integration = _pass_over(A, B, C)
    assert h.run()["promoted_done"] == [A, B, C]


def test_cli_prints_the_halt_on_stderr(h: Harness, capsys) -> None:
    write_meta(h, base_head=STALE, integration_pending=True)
    assert cli(h) == 1
    err = capsys.readouterr().err
    assert str(h.out / META) in err and mod.DELETE_RECORD_ACTION in err
    assert h.batches == []


@pytest.mark.parametrize("content", ["{", "{}"])
@pytest.mark.parametrize("own", [True, False])
def test_corrupt_record_halt_ends_with_the_action(h: Harness, capsys, own: bool, content: str) -> None:
    path = mod.default_review_output_dir(h.repo, "epic-111" if own else "epic-9", h.base) / META
    path.parent.mkdir(parents=True)
    path.write_text(content, encoding="utf-8")
    summary = h.run(output_dir="")
    assert str(path) in summary["halt_reason"]
    assert summary["halt_reason"].endswith(mod.DELETE_RECORD_ACTION)
    assert summary["halt_reason"] in capsys.readouterr().err
    assert cli(h, out=False) == 2
    err = capsys.readouterr().err
    assert str(path) in err and mod.DELETE_RECORD_ACTION in err


def test_inheritance_is_reported_once(h: Harness, capsys) -> None:
    record(h, "epic-3", h.base, story_keys=[C], integration_pending=True)  # no shared story
    paths = [
        record(h, "epic-1", h.base, story_keys=[A, B], integration_pending=True),
        record(h, "epic-2", head(h), story_keys=[A, B], integration_pending=True),
    ]
    h.integration = _pass_over(A, B)
    summary = h.run(story_keys=[A], run_base_head=head(h))
    assert summary["promoted_done"] == [A]
    section = Path(summary["report_path"]).read_text(encoding="utf-8").split("## Passe de Integração")[1]
    captured = capsys.readouterr()
    for text in (section, captured.out + captured.err):
        lines = [line for line in text.splitlines() if str(paths[0].parent) in line]
        assert len(lines) == 1
        assert str(paths[1].parent) in lines[0] and h.base[:12] in lines[0]
        assert "epic-3" not in lines[0]


def test_report_with_the_pass_off_has_no_inherited_line(h: Harness) -> None:
    record(h, "epic-1", h.base, story_keys=[A, B], integration_pending=True)
    summary = h.run(story_keys=[A], integration_pass=False)
    text = Path(summary["report_path"]).read_text(encoding="utf-8")
    assert "não executado" in text and "herdad" not in text


def test_delete_action_says_that_the_pass_can_be_skipped() -> None:
    assert "promoted without the integration pass" in mod.DELETE_RECORD_ACTION


def test_run_without_inheritance_does_not_report_one(h: Harness) -> None:
    assert "herdad" not in Path(h.run()["report_path"]).read_text(encoding="utf-8")


# ---------------------------------------------------------------------------
# Property: no story reaches done without its integration verdict
# ---------------------------------------------------------------------------

KEYS = (A, B, C)
_SUBSETS = [{A}, {B}, {C}, {A, B}, {A, C}, {B, C}, {A, B, C}]
# A valid clean pass, a failed one, or the stories that an open finding names.
_PASS = st.sampled_from(["ok", "ok", "ok", "fail", {A}, {C}, {A, B}])
_REVIEW = {
    "stories": st.sampled_from(_SUBSETS),
    "held": st.sampled_from([set(), set(), *_SUBSETS]),  # rejected by their batch in round 1
    "passes": st.tuples(_PASS, _PASS),
    "rounds": st.sampled_from([1, 1, 2]),
    "size": st.sampled_from([1, 4]),  # stories per batch
}
# A workflow run starts at HEAD, and may merge code before its review.
_RUN = st.fixed_dictionaries({"op": st.just("run"), "merges": st.booleans(), **_REVIEW})
_RERUN = st.fixed_dictionaries(
    {"op": st.just("rerun"), "base": st.sampled_from([None, None, 0, 1]), **_REVIEW}
)
_CODE = st.fixed_dictionaries({"op": st.just("code"), "story": st.sampled_from(KEYS)})
_STATUS = st.just({"op": "status"})
_STEP = st.sampled_from([_RERUN, _RERUN, _RUN, _RUN, _CODE, _STATUS]).flatmap(lambda step: step)


@pytest.fixture(scope="module")
def repo_template(tmp_path_factory) -> Harness:
    return Harness(tmp_path_factory.mktemp("template"))


def _check_sequence(template: Harness, explicit_dir: bool, steps: list[dict]) -> set[str]:
    """Run the steps, check the invariant after each one, and return what they reached."""
    with tempfile.TemporaryDirectory() as tmp, pytest.MonkeyPatch.context() as mp:
        h = object.__new__(Harness)
        h.__dict__.update(template.__dict__, passes=[], batches=[], fix_prompts=[])
        h.repo, h.out = Path(tmp).resolve() / "repo", Path(tmp).resolve() / "out"
        shutil.copytree(template.repo, h.repo)
        mp.setattr(tempfile, "tempdir", tmp)
        bases: list[str] = []  # base of each workflow run
        # Each pass: HEAD, stories, and the stories of its findings (None: no valid report).
        passes: list[tuple[str, set[str], set[str] | None]] = []
        recorded: set[str] = set()  # stories of the runs with metadata
        one_batch_runs: list[tuple[set[str], int]] = []  # stories, and the passes before the run
        reached: set[str] = set()
        now: dict = {}

        def review(spec, prompt, repo, batch_id, attempt, round_dir=None):
            rnd = 2 if "Round #2" in prompt else 1
            if batch_id != mod.INTEGRATION_BATCH_ID:
                rows = [
                    (SHORT[k], "CHANGES_REQUESTED", 0, 1, 0, "x")
                    if rnd == 1 and k in now["held"]
                    else (SHORT[k], "APPROVED", 0, 0, 0, "ok")
                    for k in KEYS
                    if f"(`{k}`)" in prompt
                ]
                return 0, make_report(rows), ""
            outcome = now["passes"][rnd - 1]
            covered = {k for k in KEYS if f"(`{k}`)" in prompt}
            if outcome == "fail":
                passes.append((head(h), covered, None))
                return 1, "", "429"
            opened = covered & outcome if isinstance(outcome, set) else set()
            passes.append((head(h), covered, opened))
            findings = [finding(*sorted(opened))] if opened else []
            return 0, report(dict.fromkeys(covered, "APPROVED"), *findings), ""

        mp.setattr(mod, "default_review_runner", review)
        mp.setattr(mod, "default_fix_runner", lambda n, m, p, r, t, command="": h.fix(n, m, p, r, t))

        def has_verdict(story: str) -> bool:
            """The last valid pass over the story is clean on it, and no code changed since."""
            valid = [p for p in passes if story in p[1] and p[2] is not None]
            if not valid:
                return False
            reviewed, _, opened = valid[-1]
            changed = git(h.repo, "diff", "--name-only", reviewed, "HEAD").splitlines()
            return story not in opened and set(changed) <= {SS}

        def needs_no_pass(stories: set[str], fresh: bool, one_batch: bool, has_base: bool) -> bool:
            """No pass was ever due: one batch saw all the stories, and none has an open pass."""
            for story in stories:
                attempts = [p for p in passes if story in p[1]]
                if attempts and attempts[-1][2] != set():
                    return False
            if fresh:
                return one_batch or not has_base
            return any(
                stories <= seen and not any(stories & p[1] for p in passes[since:])
                for seen, since in one_batch_runs
            )

        for number, now in enumerate(steps):
            if now["op"] == "code":
                commit_file(h.repo, f"{now['story']}.py", f"N = {number}\n", "code")
                continue
            if now["op"] == "status":
                text = (h.repo / SS).read_text(encoding="utf-8")
                commit_file(h.repo, SS, f"{text}# {number}\n", "chore(sprint)")
                continue
            before = {k for k in KEYS if h.status()[k] == "done"}
            left = [k for k in KEYS if k not in before]
            stories = [k for k in left if k in now["stories"]] or left
            if not stories:
                break
            out = str(h.out) if explicit_dir else ""
            one_batch = len(stories) <= now["size"]
            if now["op"] == "run":
                base = head(h) if bases else h.base
                fresh, has_base = base not in bases, True
                bases.append(base)
                if now["merges"]:
                    commit_file(h.repo, f"{stories[0]}.py", f"N = {number}\n", "merge")
            else:
                has_base = now["base"] is not None
                fresh = not (out or recorded & set(stories))
            exempt = needs_no_pass(set(stories), fresh, one_batch, has_base)
            if fresh and exempt:
                one_batch_runs.append((set(stories), len(passes)))
            if out or has_base:
                recorded |= set(stories)
            if now["op"] == "run":
                config = BatchReviewConfig(
                    repo_path=str(h.repo), story_keys=stories, run_base_head=base, output_dir=out,
                    providers=[ProviderSpec("claude", "m")], max_rounds=now["rounds"],
                    max_stories_per_batch=now["size"], integration_pass=True,
                )
                mod.execute_batch_review(config, epic_key="epic-111")
            else:
                argv = ["--repo", str(h.repo), "--stories", ",".join(stories), "--providers", "claude"]
                argv += ["--max-stories", str(now["size"]), "--max-rounds", str(now["rounds"])]
                argv += ["--output-dir", out] if out else []
                if has_base:
                    argv += ["--base-head", bases[now["base"] % len(bases)]]
                errors = io.StringIO()
                with contextlib.redirect_stderr(errors):
                    mod.main(argv)
                if "more than one review run" in errors.getvalue():
                    reached.add("several matches")
            metas = [*h.out.glob(f"**/{META}"), *(h.repo / ".git").glob(f"tea-epic-waves/**/{META}")]
            for path in metas:
                if path.parent.parent == h.out:
                    reached.add("nested directory")
                meta = json.loads(path.read_text(encoding="utf-8"))
                if meta["integration_base"] != meta["base_head"]:
                    reached.add("inheritance")
            for story in (k for k in KEYS if h.status()[k] == "done" and k not in before):
                assert exempt or has_verdict(story), f"{story} is done without a verdict in step {number}"
        return reached


def _review(op: str, stories: set, held: set = frozenset(), outcome="ok", **extra) -> dict:
    return {
        "op": op, "stories": stories, "held": held, "passes": (outcome, outcome),
        "rounds": 1, "size": 1, "base": None, "merges": False, **extra,
    }


_OPEN = _review("run", {A, B, C}, outcome={A, B})
SEQUENCES = {
    "inheritance": [
        _OPEN,
        _review("run", {A, B}, size=4, merges=True, outcome={A}),
        _review("run", {A}, merges=True, outcome="fail"),
        _review("run", {A, B}, size=4),
    ],
    "nested directory": [
        _review("run", {A, B}, outcome="fail"),
        _review("run", {A, C}, merges=True, outcome={A, C}),
        _review("rerun", {B}, base=0),
        _review("rerun", {C}, outcome={A}),
    ],
    "several matches": [
        _review("run", {A, B}, outcome="fail"),
        _review("run", {A, C}, merges=True, outcome={A}),
        _review("rerun", {A}),
        _review("rerun", {A}, base=1, outcome={C}),
    ],
    # The second run has an open finding on A, and --base-head picks the first.
    "run not chosen": [
        _review("run", {A, B}, held={A, B}),
        _review("run", {A, C}, outcome={A}),
        _review("rerun", {A}, base=0, outcome={A}),
        _review("rerun", {A}, base=0),
    ],
}


@settings(
    max_examples=80,
    deadline=None,
    derandomize=True,
    database=None,
    suppress_health_check=[HealthCheck.too_slow, HealthCheck.data_too_large],
)
@given(
    explicit_dir=st.booleans(),
    first=_RUN,
    rest=st.lists(_STEP, min_size=2, max_size=5),
)
@example(explicit_dir=True, first=_OPEN, rest=SEQUENCES["inheritance"][1:])
@example(explicit_dir=False, first=_OPEN, rest=SEQUENCES["inheritance"][1:])
@example(explicit_dir=True, first=SEQUENCES["nested directory"][0], rest=SEQUENCES["nested directory"][1:])
@example(explicit_dir=False, first=SEQUENCES["several matches"][0], rest=SEQUENCES["several matches"][1:])
@example(explicit_dir=False, first=SEQUENCES["run not chosen"][0], rest=SEQUENCES["run not chosen"][1:])
def test_no_story_is_done_without_a_verdict_on_the_current_code(
    repo_template: Harness, explicit_dir: bool, first: dict, rest: list[dict]
) -> None:
    _check_sequence(repo_template, explicit_dir, [first, *rest])


@pytest.mark.parametrize(
    "name, explicit_dir",
    [("inheritance", True), ("inheritance", False), ("nested directory", True), ("several matches", False)],
)
def test_the_examples_reach_what_they_name(repo_template: Harness, name: str, explicit_dir: bool) -> None:
    assert name in _check_sequence(repo_template, explicit_dir, SEQUENCES[name])


def test_finding_of_another_run_that_the_user_did_not_choose(repo_template: Harness) -> None:
    """Two runs hold A. The second one has an open finding on A, and --base-head picks the first."""
    _check_sequence(repo_template, False, SEQUENCES["run not chosen"])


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


def test_dry_run_changes_no_file_of_a_real_run(h: Harness, tmp_path: Path, monkeypatch) -> None:
    temp = tmp_path / "temp"
    temp.mkdir()
    monkeypatch.setattr("tempfile.tempdir", str(temp))
    state = _dry_run_state(h.repo)

    def files() -> dict[Path, bytes]:
        return {p: p.read_bytes() for root in (temp, h.repo) for p in root.rglob("*") if p.is_file()}

    real = run_node("bmad-epic-waves", "build_waves", {**state, "dry_run": False})
    before = files()
    assert Path(real["dot_path"]) in before
    planned = run_node("bmad-epic-waves", "build_waves", state)
    after = files()
    assert {p: after.get(p) for p in before} == before
    # The dry DOT points to the payloads of the dry run.
    dot = Path(planned["dot_path"]).read_text(encoding="utf-8")
    payloads = [Path(p) for p in re.findall(r"--input @(\S+)", dot)]
    assert payloads and not set(payloads) & set(before)
    assert all(json.loads(after[p])["in_worktree"] is False for p in payloads)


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
