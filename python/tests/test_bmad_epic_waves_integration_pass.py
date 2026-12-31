"""Tests for the integration pass: one read-only review of the whole epic."""

from __future__ import annotations

import json
from pathlib import Path
from typing import Callable

import pytest
import yaml

from the_edge_agent.bmad_epic_waves_batch_review import (
    INTEGRATION_BATCH_ID,
    BatchReviewConfig,
    ProviderSpec,
    ReviewBatch,
    StoryReviewInput,
    StoryVerdict,
    build_integration_review_prompt,
    combine_verdicts,
    execute_batch_review,
    parse_integration_report,
)

from test_bmad_epic_waves_batch_review import (
    commit_file,
    git,
    init_epic_repo,
    make_report,
    run_node,
)

SS = "_bmad-output/implementation-artifacts/sprint-status.yaml"
A, B, C = "111-2-alpha", "111-3-beta", "111-4-gamma"
FILES = {A: {"alpha.py": "A = 1\n"}, B: {"beta.py": "B = 1\n"}, C: {"gamma.py": "C = 1\n"}}
SHORT = {A: "111-2", B: "111-3", C: "111-4"}


def approve(*keys: str) -> str:
    return make_report([(SHORT.get(k, k), "APPROVED", 0, 0, 0, "ok") for k in keys])


def finding(*stories: str, severity: str = "MEDIUM", title: str = "Schema divergente", **extra) -> dict:
    return {
        "severity": severity,
        "stories": list(stories),
        "title": title,
        "location": "beta.py:1",
        "evidence": "campos distintos",
        "impact": "a leitura falha",
        "fix": "usar o mesmo campo",
        **extra,
    }


def fence(payload: object) -> str:
    text = payload if isinstance(payload, str) else json.dumps(payload, ensure_ascii=False, indent=1)
    return f"```json\n{text}\n```\n"


def report(stories: dict[str, str], *findings: dict) -> str:
    return fence({"stories": stories, "findings": list(findings)})


ALL_OK = {A: "APPROVED", B: "APPROVED", C: "APPROVED"}
CODEX = ProviderSpec("codex", "gpt-5.6-sol")


class Harness:
    """Fake reviewer that answers batches and the integration pass separately."""

    def __init__(self, tmp_path: Path, files: dict[str, dict[str, str]] | None = None):
        self.repo, self.base, self.tips = init_epic_repo(tmp_path, files or FILES)
        self.keys = list(files or FILES)
        self.out = tmp_path / "out"
        self.batch: Callable[[int, str], str] = lambda rnd, key: approve(key)
        self.integration: Callable[[int, ProviderSpec], tuple[int, str, str]] = (
            lambda rnd, spec: (0, report(dict.fromkeys(self.keys, "APPROVED")), "")
        )
        self.passes: list[tuple[int, str, str]] = []  # (round, harness, prompt)
        self.batches: list[tuple[int, str, str]] = []  # (round, story key, prompt)
        self.fix_prompts: list[str] = []
        self.fix_path = "fixed.py"

    def review(self, spec, prompt, repo_path, batch_id, attempt):
        rnd = next(n for n in range(1, 9) if f"Round #{n}" in prompt)
        if batch_id == INTEGRATION_BATCH_ID:
            self.passes.append((rnd, spec.harness, prompt))
            return self.integration(rnd, spec)
        key = next(k for k in self.keys if f"(`{k}`)" in prompt)
        self.batches.append((rnd, key, prompt))
        return 0, self.batch(rnd, key), ""

    def fix(self, harness, model, prompt, repo_path, timeout):
        self.fix_prompts.append(prompt)
        n = len(self.fix_prompts)
        commit_file(repo_path, self.fix_path, f"N = {n}\n", f"fix(review): round {n}")
        return 0, "BATCH_FIX_DONE", ""

    def run(self, **overrides) -> dict:
        cfg = dict(
            repo_path=str(self.repo),
            story_keys=self.keys,
            run_base_head=self.base,
            merged_tips=self.tips,
            output_dir=str(self.out),
            providers=[ProviderSpec("claude", "claude-opus-5")],
            max_stories_per_batch=1,
            integration_pass=True,
        )
        cfg.update(overrides)
        return execute_batch_review(
            BatchReviewConfig(**cfg),
            epic_key="epic-111",
            review_runner=self.review,
            fix_runner=self.fix,
            retry_delay_seconds=0.0,
        )

    def status(self) -> dict:
        return yaml.safe_load((self.repo / SS).read_text(encoding="utf-8"))["development_status"]


@pytest.fixture
def h(tmp_path: Path) -> Harness:
    return Harness(tmp_path)


# ---------------------------------------------------------------------------
# When the pass runs
# ---------------------------------------------------------------------------


def test_single_batch_skips_integration_pass(tmp_path: Path) -> None:
    h = Harness(tmp_path, {A: FILES[A]})
    summary = h.run()
    assert h.passes == []
    assert summary["promoted_done"] == [A]
    assert summary["integration"]["ran"] is False
    assert summary["halt_reason"] == ""


def test_pass_is_off_by_default_and_when_disabled(h: Harness) -> None:
    summary = h.run(integration_pass=False, integration_force=True)
    assert h.passes == []
    assert summary["integration"]["ran"] is False
    assert summary["all_approved"] is True
    assert BatchReviewConfig(repo_path=".", story_keys=[]).integration_pass is False


def test_multiple_batches_run_one_integration_pass(h: Harness) -> None:
    summary = h.run()
    assert len(h.passes) == 1
    prompt = h.passes[0][2]
    head = summary["rounds"][0]["head"]
    assert f"{h.base[:12]}..{head[:12]}" in prompt
    assert all(k in prompt for k in h.keys)
    assert "@@" not in prompt
    assert "100% READ-ONLY" in prompt and "Credential hygiene" in prompt
    assert summary["integration"] == {"ran": True, "ok": True, "reason": ""}
    assert summary["integration_findings"] == []
    assert summary["promoted_done"] == [A, B, C]


def test_force_runs_the_pass_over_the_given_stories_with_one_batch(h: Harness) -> None:
    summary = h.run(story_keys=[A], integration_force=True, integration_story_keys=[A, B, C])
    assert len(h.passes) == 1
    assert all(k in h.passes[0][2] for k in (A, B, C))
    assert [k for _, k, _ in h.batches] == [A]
    assert list(summary["verdicts"]) == [A]
    assert summary["promoted_done"] == [A]


# ---------------------------------------------------------------------------
# Combined verdict
# ---------------------------------------------------------------------------


def test_medium_finding_reopens_every_story_it_names(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding("111-2", B)), "")
    summary = h.run(max_rounds=1, auto_fix=False)
    assert summary["changes_requested"] == [A, B]
    assert summary["promoted_done"] == [C]
    assert (h.status()[A], h.status()[B], h.status()[C]) == ("review", "review", "done")
    assert summary["integration_findings"][0]["title"] == "Schema divergente"
    assert list(summary["integration_findings"][0]["involved_keys"]) == [A, B]


def test_integration_approval_does_not_lift_a_blocked_story(h: Harness) -> None:
    h.batch = lambda rnd, key: (
        make_report([(SHORT[key], "BLOCKED", 1, 0, 0, "externo")]) if key == B else approve(key)
    )
    summary = h.run()
    assert summary["blocked"] == [B]
    assert summary["promoted_done"] == [A, C]


def _verdict(verdict: str, batch_id: str) -> StoryVerdict:
    return StoryVerdict(A, "111-2", verdict, 0, 0, 0, "", batch_id, "claude", "m", 1)


def test_combine_verdicts_keeps_the_more_severe_and_the_batch_keys() -> None:
    order = ["BLOCKED", "CHANGES_REQUESTED", "ERROR", "MISSING", "APPROVED"]
    for i, left in enumerate(order):
        for j, right in enumerate(order):
            got = combine_verdicts(
                {A: _verdict(left, "B01")},
                {A: _verdict(right, "INTEGRATION"), B: _verdict("BLOCKED", "INTEGRATION")},
            )
            assert list(got) == [A]
            assert got[A].verdict == order[min(i, j)]
    assert combine_verdicts({A: _verdict("APPROVED", "B01")}, {})[A].verdict == "APPROVED"


# ---------------------------------------------------------------------------
# Failure is fail-closed
# ---------------------------------------------------------------------------


def test_failed_integration_pass_promotes_nothing(h: Harness) -> None:
    h.integration = lambda rnd, spec: (1, "", "429")
    summary = h.run(fallback_providers=[CODEX])
    assert [p[1] for p in h.passes] == ["claude", "codex"]
    assert summary["promoted_done"] == []
    assert summary["halt_reason"].startswith("integration pass")
    assert summary["integration"]["ok"] is False
    # The failure is not disguised as a story verdict.
    assert summary["approved"] == [A, B, C]
    assert summary["errored"] == []
    assert set(h.status().values()) == {"in-progress", "review"}


def test_missing_base_promotes_nothing(tmp_path: Path) -> None:
    h = Harness(tmp_path, {A: FILES[A], B: FILES[B]})
    summary = h.run(run_base_head="")
    assert h.passes == []
    assert summary["promoted_done"] == []
    assert summary["halt_reason"].startswith("integration pass")
    assert summary["integration"]["ran"] is False and summary["integration"]["ok"] is False


@pytest.mark.parametrize("base", ["0" * 40, "HEAD"])
def test_base_that_selects_no_commits_promotes_nothing(h: Harness, base: str) -> None:
    summary = h.run(run_base_head=git(h.repo, "rev-parse", "HEAD") if base == "HEAD" else base)
    assert h.passes == []
    assert summary["promoted_done"] == []
    assert summary["halt_reason"].startswith("integration pass")


def test_reviewer_that_edits_the_tree_halts(h: Harness) -> None:
    def naughty(rnd, spec):
        (h.repo / "alpha.py").write_text("A = 999\n", encoding="utf-8")
        return 0, report(ALL_OK), ""

    h.integration = naughty
    summary = h.run()
    assert "mutated" in summary["halt_reason"]
    assert summary["promoted_done"] == []


# ---------------------------------------------------------------------------
# Fix cycle
# ---------------------------------------------------------------------------


def test_pass_runs_again_after_a_fix(h: Harness) -> None:
    h.integration = lambda rnd, spec: (
        0,
        report(ALL_OK, finding("111-2", B)) if rnd == 1 else report(ALL_OK),
        "",
    )
    summary = h.run()
    assert [p[0] for p in h.passes] == [1, 2]
    assert summary["promoted_done"] == [A, B, C]
    assert summary["integration_findings"] == []
    assert "Schema divergente" in h.fix_prompts[0]
    assert "111-2, 111-3" in h.fix_prompts[0] and "usar o mesmo campo" in h.fix_prompts[0]
    # The reopened stories go back to a batch, with the finding that reopened them.
    round_two = {k: p for r, k, p in h.batches if r == 2}
    assert set(round_two) == {A, B}
    assert all("Schema divergente" in p for p in round_two.values())
    # The second pass keeps the base, sees the new HEAD and its own prior findings.
    second = h.passes[1][2]
    assert f"{h.base[:12]}..{summary['fix_commits'][0][:12]}" in second
    assert "Schema divergente" in second and "111-2, 111-3" in second


@pytest.mark.parametrize("verdict", ["CHANGES_REQUESTED", "BLOCKED"])
def test_next_pass_checks_a_story_held_back_without_a_finding(h: Harness, verdict: str) -> None:
    held = "`111-3`: " + verdict
    h.integration = lambda rnd, spec: (
        0,
        report({**ALL_OK, B: verdict}, finding(A)) if rnd == 1 else report(ALL_OK),
        "",
    )
    h.run()
    first, second = (p[2] for p in h.passes)
    assert held not in first
    assert held in second
    assert "`111-2`: APPROVED" not in second and "`111-2`: CHANGES_REQUESTED" not in second


def test_held_back_story_survives_a_failed_pass(h: Harness) -> None:
    answers = {1: (0, report({**ALL_OK, B: "CHANGES_REQUESTED"}), ""), 2: (1, "", "429")}
    h.integration = lambda rnd, spec: answers.get(rnd, (0, report(ALL_OK), ""))
    summary = h.run(max_rounds=3)
    assert "`111-3`: CHANGES_REQUESTED" in h.passes[2][2]
    assert summary["promoted_done"] == [A, B, C]


def test_symbolic_base_does_not_move_with_the_fix(h: Harness) -> None:
    h.integration = lambda rnd, spec: (
        0,
        report(ALL_OK, finding(A)) if rnd == 1 else report(ALL_OK),
        "",
    )
    h.run(run_base_head="HEAD~3")
    base = git(h.repo, "rev-parse", f"{h.base}")[:12]
    assert all(f"{base}.." in p[2] for p in h.passes) and len(h.passes) == 2


def test_finding_still_open_after_the_last_round_blocks_its_stories(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding("111-2", B)), "")
    summary = h.run()
    assert [p[0] for p in h.passes] == [1, 2]
    assert summary["changes_requested"] == [A, B]
    assert summary["promoted_done"] == [C]


def test_failure_in_round_one_recovers_after_fix(h: Harness) -> None:
    h.batch = lambda rnd, key: (
        make_report([("111-2", "CHANGES_REQUESTED", 0, 1, 0, "Bug local")])
        if key == A and rnd == 1
        else approve(key)
    )
    h.integration = lambda rnd, spec: (1, "", "429") if rnd == 1 else (0, report(ALL_OK), "")
    summary = h.run()
    assert summary["halt_reason"] == ""
    assert summary["integration"] == {"ran": True, "ok": True, "reason": ""}
    assert summary["promoted_done"] == [A, B, C]


def test_failure_after_a_fix_keeps_the_unverified_finding_open(h: Harness) -> None:
    h.integration = lambda rnd, spec: (
        (0, report(ALL_OK, finding("111-2", B)), "") if rnd == 1 else (1, "", "429")
    )
    summary = h.run()
    assert summary["halt_reason"].startswith("integration pass")
    assert summary["promoted_done"] == []
    assert summary["changes_requested"] == [A, B]
    assert [f["title"] for f in summary["integration_findings"]] == ["Schema divergente"]


def test_fix_over_a_story_blocked_by_the_pass_sends_it_back_to_a_batch(h: Harness) -> None:
    """Its batch approval predates the fix, so a later pass alone cannot lift it."""
    h.fix_path = "beta.py"
    h.integration = lambda rnd, spec: (
        0,
        report({**ALL_OK, B: "BLOCKED"}, finding(A)) if rnd == 1 else report(ALL_OK),
        "",
    )
    summary = h.run()
    assert {k for r, k, _ in h.batches if r == 2} == {A, B}
    assert summary["promoted_done"] == [A, B, C]


def test_open_finding_only_on_outside_stories_halts(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding(B, C)), "")
    summary = h.run(
        story_keys=[A], integration_force=True, integration_story_keys=[A, B, C], auto_fix=False
    )
    assert summary["approved"] == [A]
    assert summary["promoted_done"] == []
    assert summary["halt_reason"].startswith("integration pass")
    assert B in summary["halt_reason"]


def test_outside_story_rejected_without_a_finding_halts(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report({**ALL_OK, B: "CHANGES_REQUESTED"}), "")
    summary = h.run(
        story_keys=[A], integration_force=True, integration_story_keys=[A, B, C], auto_fix=False
    )
    assert summary["promoted_done"] == []
    assert B in summary["halt_reason"]


def test_finding_only_on_outside_stories_enters_the_fix_cycle(h: Harness) -> None:
    h.integration = lambda rnd, spec: (
        0,
        report(ALL_OK, finding(B, C)) if rnd == 1 else report(ALL_OK),
        "",
    )
    summary = h.run(story_keys=[A], integration_force=True, integration_story_keys=[A, B, C])
    assert "Schema divergente" in h.fix_prompts[0]
    assert summary["halt_reason"] == ""
    assert summary["promoted_done"] == [A]


# ---------------------------------------------------------------------------
# Fallback and cache
# ---------------------------------------------------------------------------


def test_finding_without_known_story_uses_fallback_provider(h: Harness) -> None:
    h.integration = lambda rnd, spec: (
        0,
        report(ALL_OK, finding("999-9")) if spec.harness == "claude" else report(ALL_OK),
        "",
    )
    summary = h.run(fallback_providers=[CODEX])
    assert [p[1] for p in h.passes] == ["claude", "codex"]
    assert summary["promoted_done"] == [A, B, C]


REFUSAL = "Não consegui ler o intervalo do git. Nenhum veredito foi emitido.\n"


@pytest.mark.parametrize(
    "answer, reason",
    [
        (REFUSAL, "found 0"),
        (report({**ALL_OK, B: "REPROVADO"}), "REPROVADO"),
        (report(ALL_OK, finding(A, severity="CRÍTICO")), "CRÍTICO"),
        (report({A: "APPROVED", B: "APPROVED"}), "stories"),
        (report(ALL_OK, finding(A)) + report(ALL_OK), "found 2"),
        ("1. " + report(ALL_OK, finding(A)) + report(ALL_OK), "found 2"),
        (report(ALL_OK, finding(A)).replace("campos distintos", "\\ud800"), "UTF-8"),
    ],
    ids=[
        "refusal",
        "verdict",
        "severity",
        "missing-story",
        "two-blocks",
        "numbered-block",
        "surrogate",
    ],
)
def test_invalid_report_from_the_only_provider_promotes_nothing(
    h: Harness, answer: str, reason: str
) -> None:
    h.integration = lambda rnd, spec: (0, answer, "")
    summary = h.run()
    assert len(h.passes) == 1
    assert summary["promoted_done"] == []
    assert "done" not in h.status().values()
    assert summary["halt_reason"].startswith("integration pass")
    assert reason in summary["integration"]["reason"]


def test_reason_is_of_the_last_provider_only(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, REFUSAL, "") if spec.harness == "claude" else (1, "", "429")
    summary = h.run(fallback_providers=[CODEX])
    assert "found 0" not in summary["integration"]["reason"]
    assert "rc=1" in summary["integration"]["reason"]


def test_pending_story_missing_from_the_given_list_is_still_reviewed(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding(A)), "")
    summary = h.run(story_keys=[A, B], integration_story_keys=[C], max_rounds=1, auto_fix=False)
    assert all(k in h.passes[0][2] for k in (A, B, C))
    assert summary["changes_requested"] == [A]
    assert summary["promoted_done"] == [B]


CACHE_RUN = dict(max_rounds=1, auto_fix=False, promote_approved=False)


def test_cache_is_reused_only_for_the_same_range(h: Harness) -> None:
    h.run(**CACHE_RUN)
    h.run(**CACHE_RUN)
    assert len(h.passes) == 1
    # Same HEAD, wider range: the cached report did not cover it.
    summary = h.run(run_base_head=git(h.repo, "rev-parse", f"{h.base}^"), **CACHE_RUN)
    assert len(h.passes) == 2
    assert len(h.batches) == 3
    assert summary["rounds"][0]["batches"][INTEGRATION_BATCH_ID]["status"] == "ok"


def test_invalid_cached_report_is_not_reused(h: Harness) -> None:
    h.run(**CACHE_RUN)
    cached = h.out / "round-1" / "INTEGRATION.md"
    header = cached.read_text(encoding="utf-8").splitlines()[0]
    cached.write_text(f"{header}\n{REFUSAL}", encoding="utf-8")
    assert h.run(**CACHE_RUN)["all_approved"] is True
    assert len(h.passes) == 2


# ---------------------------------------------------------------------------
# Report format
# ---------------------------------------------------------------------------


BATCH = ReviewBatch(
    INTEGRATION_BATCH_ID,
    "Epic",
    "111",
    tuple(StoryReviewInput(k, SHORT[k], "111", f"{k}.md") for k in (A, B, C)),
)


def _parse(md: str):
    return parse_integration_report(md, BATCH, provider="claude", model="m", round_num=2)


def test_finding_reopens_the_approved_stories_that_it_names() -> None:
    parsed = _parse(
        report(
            {"111-2": "APPROVED", B: "BLOCKED", C: "CHANGES_REQUESTED"},
            finding("111-2", B, severity="HIGH"),
            finding(A, severity="CRITICAL", title="Rota duplicada"),
            finding(A),
        )
    )
    assert parsed.table_found is True
    assert parsed.warnings == () and parsed.missing_keys == ()
    got = {k: (v.verdict, v.critical, v.high, v.medium) for k, v in parsed.verdicts.items()}
    assert got == {
        A: ("CHANGES_REQUESTED", 1, 1, 1),
        B: ("BLOCKED", 0, 1, 0),
        C: ("CHANGES_REQUESTED", 0, 0, 0),
    }
    first = parsed.findings[0]
    assert first.involved_keys == (A, B)
    assert (first.severity, first.title, first.location) == ("HIGH", "Schema divergente", "beta.py:1")
    assert (first.batch_id, first.round_num) == (INTEGRATION_BATCH_ID, 2)
    for text in ("111-2, 111-3", "campos distintos", "a leitura falha", "usar o mesmo campo"):
        assert text in first.body


@pytest.mark.parametrize("newline", ["\n", "\r\n"])
def test_prose_around_the_block_is_ignored(newline: str) -> None:
    md = (
        "# Review\n\n### [HIGH] [111-2] Título\n- arr[low] e [CRITICAL]\n\n```python\nx = 1\n```\n\n"
        + report(ALL_OK, finding(C, evidence="veja ```json e\n```\nno README"))
        + "\n## Conclusão\n**[HIGH]** fim.\n"
    )
    parsed = _parse(md.replace("\n", newline))
    assert parsed.table_found is True
    assert [f.involved_keys for f in parsed.findings] == [(C,)]
    assert parsed.verdicts[A].verdict == "APPROVED"


def _without(d: dict, key: str) -> dict:
    return {k: v for k, v in d.items() if k != key}


GOOD = json.dumps({"stories": ALL_OK, "findings": []})
INVALID = {
    "empty answer": "",
    "no block": REFUSAL,
    "block without language": GOOD.join(["```\n", "\n```\n"]),
    "unclosed block": f"```json\n{GOOD}\n",
    "two blocks": fence(GOOD) * 2,
    "second block in another style": fence(GOOD) + f"> ~~~ JSON\n> {GOOD}\n> ~~~\n",
    "numbered block before": "1. " + fence(GOOD) + fence(GOOD),
    "numbered block after": fence(GOOD) + "1. " + fence(GOOD),
    "labelled block before": "Resultado: " + fence(GOOD) + fence(GOOD),
    "labelled block after": fence(GOOD) + "Resultado: " + fence(GOOD),
    "labelled tilde block before": f"Resultado: ~~~json\n{GOOD}\n~~~\n" + fence(GOOD),
    "only a numbered block": "1. " + fence(GOOD),
    "surrogate in a text": report(ALL_OK, finding(A)).replace("campos distintos", "\\ud800"),
    "surrogate in a key": report(ALL_OK).replace('"findings"', '"\\ud800": 1, "findings"'),
    "surrogate in a verdict": report(ALL_OK).replace("APPROVED", "\\ud800", 1),
    "invalid JSON": fence(GOOD[:-1]),
    "text after the JSON": fence(GOOD + " ok"),
    "too deep": fence("[" * 200_000),
    "duplicate root key": fence(GOOD[:-1] + ', "findings": []}'),
    "duplicate story": fence(GOOD.replace(f'"{A}"', f'"{A}": "BLOCKED", "{A}"')),
    "duplicate finding key": fence(
        json.dumps({"stories": ALL_OK, "findings": [finding(A)]}).replace(
            '"title"', '"title": "x", "title"'
        )
    ),
    "root is a list": fence([]),
    "root key missing": fence({"stories": ALL_OK}),
    "root key unknown": fence({"stories": ALL_OK, "findings": [], "notes": "x"}),
    "stories is a list": fence({"stories": [A, B, C], "findings": []}),
    "story missing": report(_without(ALL_OK, B)),
    "story unknown": report({**ALL_OK, "999-9": "APPROVED"}),
    "story twice, by key and short id": report({**ALL_OK, "111-2": "APPROVED"}),
    "verdict translated": report({**ALL_OK, A: "REPROVADO"}),
    "verdict in lower case": report({**ALL_OK, A: "approved"}),
    "verdict with space": report({**ALL_OK, A: "APPROVED "}),
    "verdict is null": report({**ALL_OK, A: None}),
    "verdict is a list": report({**ALL_OK, A: ["APPROVED"]}),
    "findings is an object": fence({"stories": ALL_OK, "findings": {}}),
    "findings is null": fence({"stories": ALL_OK, "findings": None}),
    "finding is a string": fence({"stories": ALL_OK, "findings": ["defeito"]}),
    "finding key missing": report(ALL_OK, _without(finding(A), "fix")),
    "finding key unknown": report(ALL_OK, finding(A, note="x")),
    "severity translated": report(ALL_OK, finding(A, severity="CRÍTICO")),
    "severity LOW": report(ALL_OK, finding(A, severity="LOW")),
    "severity in lower case": report(ALL_OK, finding(A, severity="high")),
    "finding without stories": report(ALL_OK, finding()),
    "finding stories is a string": report(ALL_OK, finding(A, stories=A)),
    "finding with an unknown story": report(ALL_OK, finding(A, "999-9")),
    "finding story is not a string": report(ALL_OK, finding(A, stories=[[A]])),
    "text is null": report(ALL_OK, finding(A, evidence=None)),
    "text is a number": report(ALL_OK, finding(A, location=12)),
    "title is empty": report(ALL_OK, finding(A, title=" ")),
}


@pytest.mark.parametrize("name", INVALID)
def test_invalid_report(name: str) -> None:
    parsed = _parse(INVALID[name])
    assert parsed.table_found is False
    assert parsed.verdicts == {} and parsed.findings == ()
    assert len(parsed.warnings) == 1 and 0 < len(parsed.warnings[0]) < 250


def test_prompt_example_has_the_accepted_shape() -> None:
    prompt = build_integration_review_prompt(
        BATCH, repo_path="/repo", base_sha="a" * 12, head_sha="b" * 12
    )
    assert _parse(prompt).table_found is False  # the placeholders are not an answer
    filled = prompt.replace("APPROVED|CHANGES_REQUESTED|BLOCKED", "APPROVED")
    parsed = _parse(filled.replace("CRITICAL|HIGH|MEDIUM", "HIGH"))
    assert parsed.table_found is True, parsed.warnings
    assert len(parsed.findings) == 1


# ---------------------------------------------------------------------------
# Report and YAML
# ---------------------------------------------------------------------------


def test_report_has_integration_section(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding("111-2", B)), "")
    summary = h.run(max_rounds=1, auto_fix=False)
    text = Path(summary["report_path"]).read_text(encoding="utf-8")
    section = text.split("## Passe de Integração", 1)[1]
    assert "Schema divergente" in section
    assert A in section and B in section


def _dry_run_state(repo: Path, **extra) -> dict:
    return {
        "repo_path": str(repo),
        "epic_num": "111",
        "epic_key": "epic-111",
        "candidates": [{"key": k, "title": k, "epic_num": "111"} for k in (A, B)],
        "stories": [],
        "deps": {},
        "graph_output": {"content": "ANALYSIS: independent"},
        "dry_run": True,
        "review_mode": "batch_end",
        "review_harness": "claude",
        **extra,
    }


@pytest.mark.parametrize(
    "extra, printed",
    [
        ({"batch_review_max_stories": 1}, True),
        ({"batch_review_max_stories": 4}, False),
        ({"batch_review_max_stories": 1, "batch_review_integration_pass": False}, False),
    ],
)
def test_dry_run_plan_shows_the_integration_pass(
    tmp_path: Path, capsys, extra: dict, printed: bool
) -> None:
    repo, _, _ = init_epic_repo(tmp_path, {A: FILES[A], B: FILES[B]})
    run_node("bmad-epic-waves", "build_waves", _dry_run_state(repo, **extra))
    out = capsys.readouterr().out
    assert any(ln.strip().startswith("INTEGRATION ") for ln in out.splitlines()) is printed


@pytest.mark.parametrize("value, expected", [(None, True), (True, True), (False, False)])
def test_batch_review_node_passes_the_integration_input(
    tmp_path: Path, monkeypatch, value, expected: bool
) -> None:
    from the_edge_agent import bmad_epic_waves_batch_review as mod

    seen: list[BatchReviewConfig] = []
    monkeypatch.setattr(mod, "execute_batch_review", lambda cfg, **kw: seen.append(cfg) or {})
    state = {"repo_path": str(tmp_path), "review_mode": "batch_end", "marked_review": [A]}
    if value is not None:
        state["batch_review_integration_pass"] = value
    run_node("bmad-epic-waves", "batch_review", state)
    assert seen[0].integration_pass is expected
