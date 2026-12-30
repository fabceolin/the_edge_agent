"""Tests for deferred end-of-epic batch review (review_mode='batch_end') and defer_tests."""

from __future__ import annotations

import json
import os
import subprocess
import sys
import textwrap
from pathlib import Path

import pytest
import yaml

from the_edge_agent.bmad_epic_waves_batch_review import (
    BatchReviewConfig,
    ProviderSpec,
    ReviewBatch,
    StoryReviewInput,
    build_fix_command,
    build_review_command,
    compute_short_ids,
    discover_story_review_inputs,
    execute_batch_review,
    parse_batch_review_report,
    plan_review_batches,
    resolve_review_providers,
)

ROOT = Path(__file__).parents[2]
WORKFLOWS = ROOT / "examples/workflows"


def git(repo: Path, *args: str) -> str:
    return subprocess.run(
        ["git", *args], cwd=repo, capture_output=True, text=True, check=True
    ).stdout.strip()


def commit_file(repo: Path, rel: str, content: str, message: str) -> str:
    path = repo / rel
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content, encoding="utf-8")
    git(repo, "add", rel)
    git(repo, "commit", "-m", message)
    return git(repo, "rev-parse", "HEAD")


def init_epic_repo(
    tmp_path: Path,
    story_files: dict[str, dict[str, str]],
) -> tuple[Path, str, dict[str, str]]:
    """Create a git repo with merged story branches and sprint-status in 'review'."""
    repo = tmp_path / "repo"
    repo.mkdir(parents=True, exist_ok=True)
    git(repo, "init", "-b", "main")
    git(repo, "config", "user.name", "Test")
    git(repo, "config", "user.email", "test@example.com")

    ss_lines = [
        "# Sprint status header comment",
        "last_updated: 2026-12-01",
        "development_status:",
        "  epic-111: in-progress",
    ]
    for key in story_files:
        ss_lines.append(f"  {key}: review  # merged without per-story review")
    commit_file(
        repo,
        "_bmad-output/implementation-artifacts/sprint-status.yaml",
        "\n".join(ss_lines) + "\n",
        "init sprint-status",
    )
    for key in story_files:
        commit_file(
            repo,
            f"_bmad-output/implementation-artifacts/{key}.md",
            f"# Story {key}\n\n## Acceptance Criteria\n- Must work.\n",
            f"docs: add story {key}",
        )
    base_head = git(repo, "rev-parse", "HEAD")

    merged_tips: dict[str, str] = {}
    for key, files in story_files.items():
        branch = f"story/{key}"
        git(repo, "switch", "-c", branch)
        for rel, content in files.items():
            path = repo / rel
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(content, encoding="utf-8")
            git(repo, "add", rel)
        git(repo, "commit", "-m", f"feat(story-{key}): implement {key}")
        merged_tips[key] = git(repo, "rev-parse", "HEAD")
        git(repo, "switch", "main")
        git(repo, "merge", "--no-ff", branch, "-m", f"merge: story {key} (bmad-epic-waves)")

    return repo, base_head, merged_tips


def make_report(rows: list[tuple[str, str, int, int, int, str]], findings: str = "") -> str:
    table = [
        "# Review — Batch",
        "",
        "## Veredito por Story",
        "",
        "| Story | Veredito | Critical | High | Medium | Resumo |",
        "| :--- | :--- | :-: | :-: | :-: | :--- |",
    ]
    for story, verdict, c, h, m, summary in rows:
        table.append(f"| `{story}` | {verdict} | {c} | {h} | {m} | {summary} |")
    table.extend(["", "## Achados Verificados", ""])
    table.append(findings.strip() or "Nenhum achado CRITICAL, HIGH ou MEDIUM verificado no HEAD.")
    return "\n".join(table) + "\n"


def run_node(workflow: str, name: str, state: dict):
    spec = yaml.safe_load((WORKFLOWS / f"{workflow}.yaml").read_text(encoding="utf-8"))
    code = next(node["run"] for node in spec["nodes"] if node["name"] == name)
    namespace: dict = {}
    exec("def node(state):\n" + textwrap.indent(code, "    "), namespace)
    return namespace["node"](state)


# ---------------------------------------------------------------------------
# Batch planning, provider resolution, CLI commands
# ---------------------------------------------------------------------------


def test_plan_review_batches_groups_by_epic_naturally_and_balances_chunks() -> None:
    keys = [f"111-{i}-story" for i in range(2, 13)] + [f"112-{i}-story" for i in range(1, 6)]
    sids = compute_short_ids(keys)
    stories = [
        StoryReviewInput(key=k, short_id=sids[k], epic_num=k.split("-")[0], story_file=f"{k}.md")
        for k in reversed(keys)
    ]

    batches = plan_review_batches(stories, max_stories=4, num_providers=2)

    # Epic 111 has 11 stories -> balanced chunks [4, 4, 3]; Epic 112 has 5 -> [3, 2].
    assert [len(b.stories) for b in batches] == [4, 4, 3, 3, 2]
    assert [b.batch_id for b in batches] == [
        "B01-epic-111a",
        "B02-epic-111b",
        "B03-epic-111c",
        "B04-epic-112a",
        "B05-epic-112b",
    ]
    # Natural numeric ordering: 111-2 before 111-10.
    assert [s.short_id for s in batches[0].stories] == ["111-2", "111-3", "111-4", "111-5"]
    assert [s.short_id for s in batches[2].stories] == ["111-10", "111-11", "111-12"]
    # Round-robin across 2 provider pools.
    assert [b.primary_provider_idx for b in batches] == [0, 1, 0, 1, 0]


def test_compute_short_ids_falls_back_to_full_key_on_collision() -> None:
    sids = compute_short_ids(["11-1-alpha", "11-1-beta", "11-2-gamma"])
    assert sids == {"11-1-alpha": "11-1-alpha", "11-1-beta": "11-1-beta", "11-2-gamma": "11-2"}


def test_resolve_review_providers_supports_pools_and_fallback() -> None:
    pools, fallbacks = resolve_review_providers(
        review_harness="agy",
        review_model="claude-opus-5-5-high",
        review_fallback_harness="claude",
        max_parallel=3,
    )
    assert len(pools) == 1 and pools[0].harness == "agy" and pools[0].model == "claude-opus-5-5-high"
    assert pools[0].workers == 3
    assert len(fallbacks) == 1 and fallbacks[0].harness == "claude" and fallbacks[0].model == "claude-opus-5"

    dual, fb2 = resolve_review_providers(
        batch_review_providers=["claude", {"harness": "codex", "model": "gpt-5.6-sol", "workers": 2}],
    )
    assert [(p.harness, p.model, p.workers) for p in dual] == [
        ("claude", "claude-opus-5", 4),
        ("codex", "gpt-5.6-sol", 2),
    ]
    assert fb2 == []

    with pytest.raises(ValueError):
        resolve_review_providers(review_harness="unknown")


def test_cli_commands_enforce_read_only_for_reviewers_and_write_for_fix(tmp_path: Path) -> None:
    claude_cmd = build_review_command(ProviderSpec("claude", "claude-opus-5", effort="high"))
    assert "--disallowedTools" in claude_cmd and "Edit" in claude_cmd and "Write" in claude_cmd

    codex_out = tmp_path / "out.md"
    codex_cmd = build_review_command(ProviderSpec("codex", "gpt-5.6-sol", effort="high"), codex_out)
    assert codex_cmd[:4] == ["codex", "exec", "-s", "read-only"]
    assert "-o" in codex_cmd and str(codex_out) in codex_cmd

    agy_cmd = build_review_command(ProviderSpec("agy", "claude-opus-5-5-high"))
    assert "-p" not in agy_cmd and "--mode" not in agy_cmd
    assert "--disable-slash-commands" in agy_cmd and "--model" in agy_cmd

    fix_cmd = build_fix_command("codex", "gpt-5.6-sol")
    assert "--yolo" in fix_cmd and "-s" not in fix_cmd


# ---------------------------------------------------------------------------
# Fail-closed parser tests
# ---------------------------------------------------------------------------


def test_parser_fail_closed_on_missing_story_and_contradictory_approved() -> None:
    s1 = StoryReviewInput("111-2-a", "111-2", "111", "111-2-a.md")
    s2 = StoryReviewInput("111-3-b", "111-3", "111", "111-3-b.md")
    s3 = StoryReviewInput("111-4-c", "111-4", "111", "111-4-c.md")
    batch = ReviewBatch("B01-epic-111", "Epic 111", "111", (s1, s2, s3))

    md = make_report(
        rows=[
            ("111-2", "APPROVED", 0, 1, 0, "marked approved by mistake despite 1 high"),
            ("111-3-b", "APPROVED", 0, 0, 0, "clean in table but has HIGH finding below"),
            # 111-4 intentionally omitted!
        ],
        findings=(
            "### [HIGH] [111-3] Missing tenant filter — `app/views.py:42`\n"
            "- **Prova no HEAD:** query sem filtro de tenant.\n"
            "- **Impacto:** vazamento entre clientes.\n"
            "- **Correção cirúrgica:** adicionar `.filter(tenant=req.tenant)`.\n"
        ),
    )

    parsed = parse_batch_review_report(md, batch, provider="claude", model="claude-opus-5", round_num=1)

    assert parsed.table_found is True
    assert parsed.verdicts["111-2-a"].verdict == "CHANGES_REQUESTED"
    assert parsed.verdicts["111-3-b"].verdict == "CHANGES_REQUESTED"
    assert parsed.verdicts["111-3-b"].high == 1
    assert parsed.verdicts["111-4-c"].verdict == "MISSING"
    assert parsed.missing_keys == ("111-4-c",)
    assert len(parsed.findings) == 1
    assert parsed.findings[0].location == "app/views.py:42"


# ---------------------------------------------------------------------------
# End-to-end orchestrator flows (fallback, cache, fix+overlap, fail-closed)
# ---------------------------------------------------------------------------


def test_execute_batch_review_fallback_cache_and_promotion(tmp_path: Path) -> None:
    repo, base_head, tips = init_epic_repo(
        tmp_path,
        {
            "111-2-alpha": {"alpha.py": "ALPHA = 1\n"},
            "111-3-beta": {"beta.py": "BETA = 2\n"},
        },
    )
    # Unrelated dirty/untracked operator file must be tolerated and preserved.
    (repo / "operator_notes.tmp").write_text("do not touch\n", encoding="utf-8")

    calls: list[tuple[str, str, int]] = []

    def fake_review(spec: ProviderSpec, prompt: str, repo_path: Path, batch_id: str, attempt: int):
        calls.append((spec.harness, batch_id, attempt))
        if spec.harness == "agy":
            return 1, "", "429 RESOURCE_EXHAUSTED"
        return (
            0,
            make_report(
                [
                    ("111-2", "APPROVED", 0, 0, 0, "Tudo certo"),
                    ("111-3", "APPROVED", 0, 0, 0, "Tudo certo"),
                ]
            ),
            "",
        )

    out_dir = tmp_path / "batch-out"
    pools, fallbacks = resolve_review_providers(
        review_harness="agy", review_fallback_harness="claude"
    )
    cfg = BatchReviewConfig(
        repo_path=str(repo),
        story_keys=["111-2-alpha", "111-3-beta"],
        run_base_head=base_head,
        merged_tips=tips,
        output_dir=str(out_dir),
        providers=pools,
        fallback_providers=fallbacks,
        max_rounds=2,
        auto_fix=True,
    )
    summary = execute_batch_review(
        cfg, epic_key="epic-111", review_runner=fake_review, retry_delay_seconds=0.0
    )

    assert summary["all_approved"] is True
    assert summary["approved"] == ["111-2-alpha", "111-3-beta"]
    assert summary["promoted_done"] == ["111-2-alpha", "111-3-beta"]
    assert summary["pending_review"] == []
    assert calls == [("agy", "B01-epic-111", 1), ("claude", "B01-epic-111", 2)]
    assert Path(summary["report_path"]).is_file()
    assert Path(summary["summary_path"]).is_file()

    ss_text = (repo / "_bmad-output/implementation-artifacts/sprint-status.yaml").read_text(encoding="utf-8")
    assert "# Sprint status header comment" in ss_text
    assert "# merged without per-story review" in ss_text
    ss_parsed = yaml.safe_load(ss_text)["development_status"]
    assert ss_parsed["111-2-alpha"] == "done"
    assert ss_parsed["111-3-beta"] == "done"
    assert (repo / "operator_notes.tmp").read_text(encoding="utf-8") == "do not touch\n"

    # Re-running at the same HEAD (with promote_approved=False) uses cached batch report.
    calls.clear()
    cfg2 = BatchReviewConfig(
        repo_path=str(repo),
        story_keys=["111-2-alpha", "111-3-beta"],
        run_base_head=base_head,
        merged_tips=tips,
        output_dir=str(out_dir),
        providers=pools,
        fallback_providers=fallbacks,
        max_rounds=1,
        auto_fix=False,
        promote_approved=False,
    )
    # Note: HEAD advanced due to sprint-status promotion commit, so cache MUST invalidate (fail-closed!).
    summary2 = execute_batch_review(
        cfg2, epic_key="epic-111", review_runner=fake_review, retry_delay_seconds=0.0
    )
    assert len(calls) == 2  # cache invalidated because HEAD changed
    calls.clear()
    summary3 = execute_batch_review(
        cfg2, epic_key="epic-111", review_runner=fake_review, retry_delay_seconds=0.0
    )
    assert calls == []  # exact same HEAD -> cached!
    assert summary3["rounds"][0]["batches"]["B01-epic-111"]["status"] == "skipped_existing"


def test_execute_batch_review_fix_loop_re_verifies_overlapping_approved_story(tmp_path: Path) -> None:
    repo, base_head, tips = init_epic_repo(
        tmp_path,
        {
            "111-2-shared-a": {"shared.py": "X = 1\n"},
            "111-3-isolated": {"isolated.py": "Y = 2\n"},
            "111-4-shared-c": {"shared.py": "X = 1\nBUG = True\n"},
        },
    )

    reviewed_per_round: list[list[str]] = []

    def fake_review(spec: ProviderSpec, prompt: str, repo_path: Path, batch_id: str, attempt: int):
        round_num = 1 if "Round #1" in prompt else 2
        stories_in_prompt = [
            s for s in ("111-2", "111-3", "111-4") if f"### Story `{s}`" in prompt
        ]
        reviewed_per_round.append(stories_in_prompt)
        if round_num == 1:
            return (
                0,
                make_report(
                    [
                        ("111-2", "APPROVED", 0, 0, 0, "ok"),
                        ("111-3", "APPROVED", 0, 0, 0, "ok"),
                        ("111-4", "CHANGES_REQUESTED", 0, 1, 0, "BUG flag left true"),
                    ],
                    findings=(
                        "### [HIGH] [111-4] BUG flag left True — `shared.py:2`\n"
                        "- **Prova no HEAD:** `BUG = True`\n"
                        "- **Impacto:** falha em prod\n"
                        "- **Correção cirúrgica:** `BUG = False`\n"
                    ),
                ),
                "",
            )
        assert "VERIFICATION ROUND #2" in prompt
        return (
            0,
            make_report([(s, "APPROVED", 0, 0, 0, "verificado") for s in stories_in_prompt]),
            "",
        )

    def fake_fix(harness: str, model: str, prompt: str, repo_path: Path, timeout: int):
        assert "BUG flag left True" in prompt
        commit_file(repo_path, "shared.py", "X = 1\nBUG = False\n", "fix(review): resolve round 1")
        return 0, "BATCH_FIX_DONE", ""

    cfg = BatchReviewConfig(
        repo_path=str(repo),
        story_keys=["111-2-shared-a", "111-3-isolated", "111-4-shared-c"],
        run_base_head=base_head,
        merged_tips=tips,
        output_dir=str(tmp_path / "out"),
        providers=[ProviderSpec("claude", "claude-opus-5")],
        max_rounds=2,
        auto_fix=True,
        test_command="true",
    )
    summary = execute_batch_review(
        cfg, epic_key="epic-111", review_runner=fake_review, fix_runner=fake_fix, retry_delay_seconds=0.0
    )

    assert summary["all_approved"] is True
    assert len(summary["rounds"]) == 2
    assert len(summary["fix_commits"]) == 1
    assert summary["suite_green"] is True
    assert summary["verified_head"] == summary["fix_commits"][0]
    # Round 1 reviewed all 3; Round 2 re-verified 111-4 AND 111-2 (shared.py overlap), NOT 111-3!
    assert reviewed_per_round == [["111-2", "111-3", "111-4"], ["111-2", "111-4"]]
    assert summary["promoted_done"] == ["111-2-shared-a", "111-3-isolated", "111-4-shared-c"]


def test_execute_batch_review_review_only_promotes_only_approved(tmp_path: Path) -> None:
    repo, base_head, tips = init_epic_repo(
        tmp_path,
        {
            "111-2-ok": {"ok.py": "OK = 1\n"},
            "111-3-bad": {"bad.py": "BAD = 1\n"},
        },
    )

    def fake_review(spec, prompt, repo_path, batch_id, attempt):
        return (
            0,
            make_report(
                [
                    ("111-2", "APPROVED", 0, 0, 0, "ok"),
                    ("111-3", "CHANGES_REQUESTED", 1, 0, 0, "critical issue"),
                ],
                findings="### [CRITICAL] [111-3] Hardcoded secret — `bad.py:1`\n- **Prova no HEAD:** `BAD = 1`\n",
            ),
            "",
        )

    cfg = BatchReviewConfig(
        repo_path=str(repo),
        story_keys=["111-2-ok", "111-3-bad"],
        run_base_head=base_head,
        merged_tips=tips,
        output_dir=str(tmp_path / "out"),
        providers=[ProviderSpec("claude", "claude-opus-5")],
        max_rounds=1,
        auto_fix=False,
    )
    summary = execute_batch_review(cfg, epic_key="epic-111", review_runner=fake_review, retry_delay_seconds=0.0)

    assert summary["all_approved"] is False
    assert summary["promoted_done"] == ["111-2-ok"]
    assert summary["pending_review"] == ["111-3-bad"]
    assert len(summary["open_findings"]) == 1
    ss = yaml.safe_load((repo / "_bmad-output/implementation-artifacts/sprint-status.yaml").read_text())["development_status"]
    assert ss["111-2-ok"] == "done"
    assert ss["111-3-bad"] == "review"


def test_execute_batch_review_halts_fail_closed_when_reviewer_mutates_tree(tmp_path: Path) -> None:
    repo, base_head, tips = init_epic_repo(tmp_path, {"111-2-ok": {"ok.py": "OK = 1\n"}})

    def naughty_reviewer(spec, prompt, repo_path, batch_id, attempt):
        (repo_path / "ok.py").write_text("OK = 999\n", encoding="utf-8")
        return 0, make_report([("111-2", "APPROVED", 0, 0, 0, "ok")]), ""

    cfg = BatchReviewConfig(
        repo_path=str(repo),
        story_keys=["111-2-ok"],
        run_base_head=base_head,
        merged_tips=tips,
        output_dir=str(tmp_path / "out"),
        providers=[ProviderSpec("agy", "claude-opus-5-5-high")],
    )
    summary = execute_batch_review(cfg, epic_key="epic-111", review_runner=naughty_reviewer, retry_delay_seconds=0.0)

    assert summary["all_approved"] is False
    assert "mutated working tree" in summary["halt_reason"]
    assert summary["promoted_done"] == []
    assert summary["pending_review"] == ["111-2-ok"]


def test_execute_batch_review_halts_when_fix_touches_sprint_status_or_suite_red(tmp_path: Path) -> None:
    repo, base_head, tips = init_epic_repo(tmp_path, {"111-2-bad": {"bad.py": "BAD = 1\n"}})

    def fake_review(spec, prompt, repo_path, batch_id, attempt):
        return (
            0,
            make_report(
                [("111-2", "CHANGES_REQUESTED", 0, 1, 0, "bug")],
                findings="### [HIGH] [111-2] Bug — `bad.py:1`\n",
            ),
            "",
        )

    def bad_fix(harness, model, prompt, repo_path, timeout):
        commit_file(
            repo_path,
            "_bmad-output/implementation-artifacts/sprint-status.yaml",
            "development_status:\n  111-2-bad: done\n",
            "sneaky status edit",
        )
        return 0, "BATCH_FIX_DONE", ""

    cfg = BatchReviewConfig(
        repo_path=str(repo),
        story_keys=["111-2-bad"],
        run_base_head=base_head,
        merged_tips=tips,
        output_dir=str(tmp_path / "out"),
        providers=[ProviderSpec("claude", "claude-opus-5")],
        max_rounds=2,
        auto_fix=True,
    )
    summary = execute_batch_review(
        cfg, epic_key="epic-111", review_runner=fake_review, fix_runner=bad_fix, retry_delay_seconds=0.0
    )
    assert summary["all_approved"] is False
    assert "sprint-status.yaml" in summary["halt_reason"]
    assert summary["promoted_done"] == []


def test_execute_batch_review_defer_tests_fixes_pre_review_red_suite(tmp_path: Path) -> None:
    repo, base_head, tips = init_epic_repo(tmp_path, {"111-2-app": {"flag.txt": "FAIL\n"}})

    def fake_review(spec, prompt, repo_path, batch_id, attempt):
        return 0, make_report([("111-2", "APPROVED", 0, 0, 0, "code looks good")]), ""

    def fake_fix(harness, model, prompt, repo_path, timeout):
        assert "INTEGRATION TEST SUITE FAILURE" in prompt
        commit_file(repo_path, "flag.txt", "PASS\n", "fix(review): fix deferred integration suite")
        return 0, "BATCH_FIX_DONE", ""

    cfg = BatchReviewConfig(
        repo_path=str(repo),
        story_keys=["111-2-app"],
        run_base_head=base_head,
        merged_tips=tips,
        output_dir=str(tmp_path / "out"),
        providers=[ProviderSpec("claude", "claude-opus-5")],
        max_rounds=2,
        auto_fix=True,
        defer_tests=True,
        test_command="grep -q PASS flag.txt",
    )
    summary = execute_batch_review(
        cfg, epic_key="epic-111", review_runner=fake_review, fix_runner=fake_fix, retry_delay_seconds=0.0
    )
    assert summary["all_approved"] is True
    assert summary["suite_green"] is True
    assert len(summary["fix_commits"]) == 1
    assert summary["promoted_done"] == ["111-2-app"]


# ---------------------------------------------------------------------------
# Workflow YAML node integration tests
# ---------------------------------------------------------------------------


def test_build_waves_batch_end_forces_zero_story_reviews_and_defer_tests(tmp_path: Path, capsys) -> None:
    repo, _, _ = init_epic_repo(
        tmp_path,
        {
            "111-2-a": {"a.py": "A = 1\n"},
            "111-3-b": {"b.py": "B = 2\n"},
        },
    )
    state = {
        "repo_path": str(repo),
        "epic_num": "111",
        "epic_key": "epic-111",
        "candidates": [
            {"key": "111-2-a", "title": "A", "epic_num": "111"},
            {"key": "111-3-b", "title": "B", "epic_num": "111"},
        ],
        "stories": [],
        "deps": {},
        "graph_output": {"content": "ANALYSIS: independent"},
        "dry_run": True,
        "test_command": "pytest -q",
        "review_mode": "batch_end",
        "defer_tests": True,
        "batch_review_providers": ["claude", "codex"],
        "batch_review_max_stories": 1,
    }
    res = run_node("bmad-epic-waves", "build_waves", state)
    out = capsys.readouterr().out

    assert res["final_status"] == "dry_run"
    assert res["review_mode"] == "batch_end"
    assert res["defer_tests"] is True
    assert res["review_cycles"] == 0
    assert res["review_handoff"] == "manual"
    for payload in res["dot_payloads"].values():
        assert payload["max_review_cycles"] == 0
        assert payload["review_handoff"] == "manual"
        assert payload["defer_tests"] is True
        assert payload["test_command"] == ""
    assert "Plano projetado de batch review final (2 lote(s))" in out
    assert "claude:claude-opus-5" in out
    assert "codex:gpt-5.6-sol" in out


def test_build_waves_rejects_invalid_review_mode(tmp_path: Path) -> None:
    repo, _, _ = init_epic_repo(tmp_path, {"111-2-a": {"a.py": "A = 1\n"}})
    with pytest.raises(ValueError, match="review_mode"):
        run_node(
            "bmad-epic-waves",
            "build_waves",
            {
                "repo_path": str(repo),
                "epic_num": "111",
                "epic_key": "epic-111",
                "candidates": [{"key": "111-2-a", "title": "A", "epic_num": "111"}],
                "stories": [],
                "graph_output": {"content": "ANALYSIS: ok"},
                "dry_run": True,
                "review_mode": "sometimes",
            },
        )


def test_verify_epic_reuses_batch_review_verified_head_only_when_only_status_changed(tmp_path: Path) -> None:
    repo, _, _ = init_epic_repo(tmp_path, {"111-2-a": {"a.py": "A = 1\n"}})
    verified_head = git(repo, "rev-parse", "HEAD")
    # Simulate batch_review promoting sprint-status.yaml to done.
    commit_file(
        repo,
        "_bmad-output/implementation-artifacts/sprint-status.yaml",
        "development_status:\n  epic-111: in-progress\n  111-2-a: done\n",
        "chore(sprint): promote done",
    )

    # Even with test_command="false", verify_epic trusts verified_head because ONLY sprint-status changed.
    reused = run_node(
        "bmad-epic-waves",
        "verify_epic",
        {
            "repo_path": str(repo),
            "epic_num": "111",
            "epic_key": "epic-111",
            "sprint_status_path": "_bmad-output/implementation-artifacts/sprint-status.yaml",
            "candidates": [{"key": "111-2-a"}],
            "marked_done": ["111-2-a"],
            "marked_review": [],
            "test_command": "false",
            "batch_review_verified_head": verified_head,
            "batch_review_suite_green": True,
        },
    )
    assert reused["suite_green"] is True
    assert reused["all_done"] is True

    # If a code file changes after verified_head, verify_epic MUST re-run test_command!
    commit_file(repo, "a.py", "A = 2\n", "code drift after verify")
    rerun = run_node(
        "bmad-epic-waves",
        "verify_epic",
        {
            "repo_path": str(repo),
            "epic_num": "111",
            "epic_key": "epic-111",
            "sprint_status_path": "_bmad-output/implementation-artifacts/sprint-status.yaml",
            "candidates": [{"key": "111-2-a"}],
            "marked_done": ["111-2-a"],
            "marked_review": [],
            "test_command": "false",
            "batch_review_verified_head": verified_head,
            "batch_review_suite_green": True,
        },
    )
    assert rerun["suite_green"] is False
    assert rerun["all_done"] is False


def test_mark_done_goto_routes_to_batch_review_only_in_batch_end_mode() -> None:
    spec = yaml.safe_load((WORKFLOWS / "bmad-epic-waves.yaml").read_text(encoding="utf-8"))
    mark_node = next(n for n in spec["nodes"] if n["name"] == "mark_done")
    assert mark_node["goto"][0]["to"] == "batch_review"
    assert "batch_end" in mark_node["goto"][0]["if"]
    assert mark_node["goto"][1]["to"] == "verify_epic"
    assert {"from": "batch_review", "to": "verify_epic"} in spec["edges"]


def test_tea_cli_dry_run_smoke_with_batch_end_and_defer_tests(tmp_path: Path) -> None:
    repo, _, _ = init_epic_repo(
        tmp_path,
        {
            "111-2-a": {"a.py": "A = 1\n"},
            "111-3-b": {"b.py": "B = 2\n"},
        },
    )
    payload = {
        "arg": "epic-111",
        "repo_path": str(repo),
        "dry_run": True,
        "deps": {"111-3-b": ["111-2-a"]},
        "review_mode": "batch_end",
        "defer_tests": True,
        "batch_review_providers": ["claude", "codex"],
        "batch_review_max_stories": 4,
        "batch_review_max_rounds": 2,
    }
    import shutil
    import sys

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
    assert "Review mode: batch_end" in combined
    assert "defer_tests=true" in combined
    assert "Plano projetado de batch review final" in combined


def test_mixed_blocked_and_changes_requested_preserves_blocked_findings_across_rounds(tmp_path: Path) -> None:
    repo, base_head, tips = init_epic_repo(
        tmp_path,
        {
            "111-2-fixable": {"fixable.py": "BUG = 1\n"},
            "111-3-blocked": {"blocked.py": "EXT = 1\n"},
        },
    )

    def fake_review(spec, prompt, repo_path, batch_id, attempt):
        if "Round #1" in prompt:
            return (
                0,
                make_report(
                    [
                        ("111-2", "CHANGES_REQUESTED", 0, 1, 0, "bug"),
                        ("111-3", "BLOCKED", 1, 0, 0, "external dependency missing"),
                    ],
                    findings=(
                        "### [HIGH] [111-2] Fixable bug — `fixable.py:1`\n- **Prova no HEAD:** `BUG = 1`\n\n"
                        "### [CRITICAL] [111-3] External blocker — `blocked.py:1`\n- **Prova no HEAD:** `EXT = 1`\n"
                    ),
                ),
                "",
            )
        return 0, make_report([("111-2", "APPROVED", 0, 0, 0, "fixed")]), ""

    def fake_fix(harness, model, prompt, repo_path, timeout):
        commit_file(repo_path, "fixable.py", "BUG = 0\n", "fix(review): fix 111-2")
        return 0, "BATCH_FIX_DONE", ""

    cfg = BatchReviewConfig(
        repo_path=str(repo),
        story_keys=["111-2-fixable", "111-3-blocked"],
        run_base_head=base_head,
        merged_tips=tips,
        output_dir=str(tmp_path / "out"),
        providers=[ProviderSpec("claude", "claude-opus-5")],
        max_rounds=2,
        auto_fix=True,
    )
    summary = execute_batch_review(
        cfg, epic_key="epic-111", review_runner=fake_review, fix_runner=fake_fix, retry_delay_seconds=0.0
    )

    assert summary["all_approved"] is False
    assert summary["promoted_done"] == ["111-2-fixable"]
    assert summary["blocked"] == ["111-3-blocked"]
    assert summary["pending_review"] == ["111-3-blocked"]
    assert len(summary["open_findings"]) == 1
    assert summary["open_findings"][0]["story_key"] == "111-3-blocked"


def test_post_fix_red_suite_blocks_promotion_even_if_round2_approves(tmp_path: Path) -> None:
    repo, base_head, tips = init_epic_repo(tmp_path, {"111-2-a": {"a.py": "A = 1\n"}})

    def fake_review(spec, prompt, repo_path, batch_id, attempt):
        if "Round #1" in prompt:
            return (
                0,
                make_report([("111-2", "CHANGES_REQUESTED", 0, 1, 0, "needs fix")], "### [HIGH] [111-2] Fix — `a.py:1`\n"),
                "",
            )
        return 0, make_report([("111-2", "APPROVED", 0, 0, 0, "ok")]), ""

    def fake_fix(harness, model, prompt, repo_path, timeout):
        commit_file(repo_path, "a.py", "A = 2\n", "fix(review): update a.py")
        return 0, "BATCH_FIX_DONE", ""

    cfg = BatchReviewConfig(
        repo_path=str(repo),
        story_keys=["111-2-a"],
        run_base_head=base_head,
        merged_tips=tips,
        output_dir=str(tmp_path / "out"),
        providers=[ProviderSpec("claude", "claude-opus-5")],
        max_rounds=2,
        auto_fix=True,
        test_command="false",
    )
    summary = execute_batch_review(
        cfg, epic_key="epic-111", review_runner=fake_review, fix_runner=fake_fix, retry_delay_seconds=0.0
    )

    assert summary["suite_green"] is False
    assert summary["all_approved"] is False
    assert summary["promoted_done"] == []
    assert summary["pending_review"] == ["111-2-a"]


def test_batch_review_and_summary_nodes_integrate_cleanly(tmp_path: Path, monkeypatch, capsys) -> None:
    repo, base_head, tips = init_epic_repo(tmp_path, {"111-2-a": {"a.py": "A = 1\n"}})

    from the_edge_agent import bmad_epic_waves_batch_review as mod

    def fake_default_review(spec, prompt, repo_path, batch_id, attempt, round_dir=None):
        return 0, make_report([("111-2", "APPROVED", 0, 0, 0, "aprovada")]), ""

    monkeypatch.setattr(mod, "default_review_runner", fake_default_review)

    br_state = {
        "repo_path": str(repo),
        "epic_key": "epic-111",
        "review_mode": "batch_end",
        "marked_done": [],
        "marked_review": ["111-2-a"],
        "merged_tips": tips,
        "run_base_head": base_head,
        "batch_review_output_dir": str(tmp_path / "br-out"),
        "review_harness": "claude",
        "defer_tests": True,
        "test_command": "true",
    }
    br_out = run_node("bmad-epic-waves", "batch_review", br_state)

    assert br_out["marked_done"] == ["111-2-a"]
    assert br_out["marked_review"] == []
    assert br_out["batch_review_suite_green"] is True
    assert Path(br_out["batch_review_report_path"]).is_file()

    capsys.readouterr()
    sum_out = run_node(
        "bmad-epic-waves",
        "summary",
        {
            **br_state,
            **br_out,
            "all_done": True,
            "done_count": 1,
            "total_count": 1,
            "suite_green": True,
        },
    )
    rendered = capsys.readouterr().out
    assert sum_out["final_status"] == "completed"
    assert "Batch review final (review_mode=batch_end): 1/1 APPROVED" in rendered
    assert "Relatório consolidado:" in rendered


def test_story_cycle_prompt_renders_defer_tests_flag() -> None:
    from jinja2 import Template

    spec = yaml.safe_load((WORKFLOWS / "bmad-story-cycle.yaml").read_text(encoding="utf-8"))
    dev_tpl = Template(
        next(n for n in spec["nodes"] if n["name"] == "dev_story")["with"]["messages"][0]["content"]
    )
    finish_tpl = Template(
        next(n for n in spec["nodes"] if n["name"] == "finish_story")["with"]["messages"][0]["content"]
    )
    base_state = {
        "in_worktree": True,
        "repo_path": "/tmp/wt",
        "sprint_status_path": "sprint-status.yaml",
        "communication_language": "Português",
        "document_output_language": "Português",
        "user_name": "Tester",
        "story_key": "111-2-a",
        "epic_num": "111",
        "title": "A",
        "story_path": "111-2-a.md",
        "skills_dir": ".agent/skills",
        "target_branch": "main",
        "review_status": "SKIPPED",
        "review_handoff": "manual",
    }
    deferred_dev = dev_tpl.render(state={**base_state, "defer_tests": True, "test_command": ""})
    normal_dev = dev_tpl.render(state={**base_state, "defer_tests": False, "test_command": "make test"})
    deferred_finish = finish_tpl.render(state={**base_state, "defer_tests": True, "test_command": ""})
    normal_finish = finish_tpl.render(state={**base_state, "defer_tests": False, "test_command": "make test"})

    assert "TESTES ADIADOS" in deferred_dev and "BASELINE:" not in deferred_dev
    assert "BASELINE:" in normal_dev and "make test" in normal_dev
    assert "defer_tests=true" in deferred_finish
    assert "Rode `make test`" in normal_finish


def test_cli_main_from_sprint_status(tmp_path: Path, monkeypatch) -> None:
    from the_edge_agent import bmad_epic_waves_batch_review as mod

    repo, _, _ = init_epic_repo(tmp_path, {"111-2-a": {"a.py": "A = 1\n"}})

    def fake_default_review(spec, prompt, repo_path, batch_id, attempt, round_dir=None):
        return 0, make_report([("111-2", "APPROVED", 0, 0, 0, "ok")]), ""

    monkeypatch.setattr(mod, "default_review_runner", fake_default_review)

    rc = mod.main(
        [
            "--repo",
            str(repo),
            "--stories",
            "from-sprint-status",
            "--providers",
            "claude",
            "--output-dir",
            str(tmp_path / "cli-out"),
            "--max-rounds",
            "1",
        ]
    )
    assert rc == 0
    ss = yaml.safe_load((repo / "_bmad-output/implementation-artifacts/sprint-status.yaml").read_text())["development_status"]
    assert ss["111-2-a"] == "done"


@pytest.mark.skipif(os.name == "nt", reason="POSIX process-group isolation tests")
def test_run_cli_with_process_group_kills_orphan_and_enforces_idle_timeout(tmp_path: Path) -> None:
    import time
    import the_edge_agent.bmad_epic_waves_batch_review as mod

    def pid_alive(pid: int) -> bool:
        try:
            os.kill(pid, 0)
            return True
        except ProcessLookupError:
            return False
        except PermissionError:
            return True

    # 1. Parent exits cleanly after spawning a leaked grandchild holding stdout open.
    pid_file_1 = tmp_path / "orphan1.pid"
    script_1 = (
        "import subprocess, sys\n"
        "child = subprocess.Popen([sys.executable, '-c', 'import time; time.sleep(60)'])\n"
        f"open({str(pid_file_1)!r}, 'w').write(str(child.pid))\n"
        "print('REVIEW_OK', flush=True)\n"
    )
    t0 = time.monotonic()
    rc, stdout, _ = mod._run_cli_with_process_group(
        [sys.executable, "-c", script_1],
        prompt="",
        cwd=tmp_path,
        timeout=15,
        idle_timeout=5,
        pipe_drain_grace=0.2,
    )
    assert rc == 0
    assert stdout == "REVIEW_OK"
    assert time.monotonic() - t0 < 4.0
    orphan_pid = int(pid_file_1.read_text().strip())
    time.sleep(0.1)
    assert not pid_alive(orphan_pid)

    # 2. Parent hangs silently after spawning a grandchild -> idle_timeout kills both.
    pid_file_2 = tmp_path / "orphan2.pid"
    script_2 = (
        "import os, subprocess, sys, time\n"
        "child = subprocess.Popen([sys.executable, '-c', 'import time; time.sleep(60)'])\n"
        f"open({str(pid_file_2)!r}, 'w').write(f'{{os.getpid()}},{{child.pid}}')\n"
        "print('STARTED', flush=True)\n"
        "time.sleep(60)\n"
    )
    t1 = time.monotonic()
    with pytest.raises(subprocess.TimeoutExpired) as exc_info:
        mod._run_cli_with_process_group(
            [sys.executable, "-c", script_2],
            prompt="",
            cwd=tmp_path,
            timeout=30,
            idle_timeout=0.4,
            pipe_drain_grace=0.2,
        )
    assert time.monotonic() - t1 < 4.0
    assert "idle-timed out" in (exc_info.value.stderr or "")
    p_pid, c_pid = (int(x) for x in pid_file_2.read_text().strip().split(","))
    time.sleep(0.1)
    assert not pid_alive(p_pid)
    assert not pid_alive(c_pid)


def test_batch_review_and_fix_prompts_include_background_task_hygiene(tmp_path: Path) -> None:
    import the_edge_agent.bmad_epic_waves_batch_review as mod

    story = mod.StoryReviewInput(
        key="111-2-a",
        short_id="111-2",
        epic_num="111",
        story_file="_bmad-output/implementation-artifacts/111-2-a.md",
        merge_sha="abc1234",
        files_changed=("a.py",),
    )
    batch = mod.ReviewBatch(
        batch_id="batch-1",
        title="Epic 111",
        epic_num="111",
        stories=(story,),
    )
    review_prompt = mod.build_batch_review_prompt(
        batch=batch,
        repo_path=str(tmp_path),
        head_sha="deadbeef",
        round_num=1,
    )
    assert "manage_task" in review_prompt
    fix_prompt = mod.build_batch_fix_prompt(
        repo_path=str(tmp_path),
        target_branch="main",
        head_sha="deadbeef",
        round_num=1,
        findings=(),
        stories_to_fix=(),
    )
    assert "manage_task" in fix_prompt


