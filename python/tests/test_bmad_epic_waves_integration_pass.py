"""Tests for the integration pass: one read-only review of the whole epic."""

from __future__ import annotations

import time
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


def finding(
    heading: str, involved: str | None, severity: str = "MEDIUM", title: str = "Schema divergente"
) -> str:
    line = f"- **Stories envolvidas:** {involved}\n" if involved is not None else ""
    return (
        f"### [{severity}] [{heading}] {title} - `beta.py:1`\n{line}- **Prova no HEAD:** campos distintos.\n\n"
    )


def report(rows: dict[str, str], findings: str) -> str:
    return make_report([(SHORT.get(k, k), v, 0, 0, 0, "resumo") for k, v in rows.items()], findings)


ALL_OK = {A: "APPROVED", B: "APPROVED", C: "APPROVED"}


class Harness:
    """Fake reviewer that answers batches and the integration pass separately."""

    def __init__(self, tmp_path: Path, files: dict[str, dict[str, str]] | None = None):
        self.repo, self.base, self.tips = init_epic_repo(tmp_path, files or FILES)
        self.keys = list(files or FILES)
        self.out = tmp_path / "out"
        self.batch: Callable[[int, str], str] = lambda rnd, key: approve(key)
        self.integration: Callable[[int, ProviderSpec], tuple[int, str, str]] = (
            lambda rnd, spec: (0, approve(*self.keys), "")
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
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding("111-2", "111-2, 111-3")), "")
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
    summary = h.run(fallback_providers=[ProviderSpec("codex", "gpt-5.6-sol")])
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
        return 0, approve(*h.keys), ""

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
        report(ALL_OK, finding("111-2", "111-2, 111-3")) if rnd == 1 else approve(*h.keys),
        "",
    )
    summary = h.run()
    assert [p[0] for p in h.passes] == [1, 2]
    assert summary["promoted_done"] == [A, B, C]
    assert summary["integration_findings"] == []
    assert "Schema divergente" in h.fix_prompts[0]
    # The reopened stories go back to a batch, with the finding that reopened them.
    round_two = {k: p for r, k, p in h.batches if r == 2}
    assert set(round_two) == {A, B}
    assert all("Schema divergente" in p for p in round_two.values())
    # The second pass keeps the base, sees the new HEAD and its own prior findings.
    second = h.passes[1][2]
    assert f"{h.base[:12]}..{summary['fix_commits'][0][:12]}" in second
    assert "Schema divergente" in second


def test_symbolic_base_does_not_move_with_the_fix(h: Harness) -> None:
    h.integration = lambda rnd, spec: (
        0,
        report(ALL_OK, finding("111-2", "111-2")) if rnd == 1 else approve(*h.keys),
        "",
    )
    h.run(run_base_head="HEAD~3")
    base = git(h.repo, "rev-parse", f"{h.base}")[:12]
    assert all(f"{base}.." in p[2] for p in h.passes) and len(h.passes) == 2


def test_finding_still_open_after_the_last_round_blocks_its_stories(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding("111-2", "111-2, 111-3")), "")
    summary = h.run()
    assert [p[0] for p in h.passes] == [1, 2]
    assert summary["changes_requested"] == [A, B]
    assert summary["promoted_done"] == [C]


def test_failure_in_round_one_recovers_after_fix(h: Harness) -> None:
    h.batch = lambda rnd, key: (
        report({A: "CHANGES_REQUESTED"}, finding("111-2", None, "HIGH", "Bug local"))
        if key == A and rnd == 1
        else approve(key)
    )
    h.integration = lambda rnd, spec: (1, "", "429") if rnd == 1 else (0, approve(*h.keys), "")
    summary = h.run()
    assert summary["halt_reason"] == ""
    assert summary["integration"] == {"ran": True, "ok": True, "reason": ""}
    assert summary["promoted_done"] == [A, B, C]


def test_failure_after_a_fix_keeps_the_unverified_finding_open(h: Harness) -> None:
    h.integration = lambda rnd, spec: (
        (0, report(ALL_OK, finding("111-2", "111-2, 111-3")), "") if rnd == 1 else (1, "", "429")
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
        report({**ALL_OK, B: "BLOCKED"}, finding("111-2", "111-2")) if rnd == 1 else approve(*h.keys),
        "",
    )
    summary = h.run()
    assert {k for r, k, _ in h.batches if r == 2} == {A, B}
    assert summary["promoted_done"] == [A, B, C]


def test_open_finding_only_on_outside_stories_halts(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding("111-3", "111-3, 111-4")), "")
    summary = h.run(
        story_keys=[A], integration_force=True, integration_story_keys=[A, B, C], auto_fix=False
    )
    assert summary["approved"] == [A]
    assert summary["promoted_done"] == []
    assert summary["halt_reason"].startswith("integration pass")
    assert B in summary["halt_reason"]


def test_outside_story_rejected_without_a_finding_halts(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report({**ALL_OK, B: "CHANGES_REQUESTED"}, ""), "")
    summary = h.run(
        story_keys=[A], integration_force=True, integration_story_keys=[A, B, C], auto_fix=False
    )
    assert summary["promoted_done"] == []
    assert B in summary["halt_reason"]


def test_finding_only_on_outside_stories_enters_the_fix_cycle(h: Harness) -> None:
    h.integration = lambda rnd, spec: (
        0,
        report(ALL_OK, finding("111-3", "111-3, 111-4")) if rnd == 1 else approve(*h.keys),
        "",
    )
    summary = h.run(story_keys=[A], integration_force=True, integration_story_keys=[A, B, C])
    assert "Schema divergente" in h.fix_prompts[0]
    assert summary["halt_reason"] == ""
    assert summary["promoted_done"] == [A]


# ---------------------------------------------------------------------------
# Fallback, cache and parser
# ---------------------------------------------------------------------------


def test_finding_without_known_story_uses_fallback_provider(h: Harness) -> None:
    h.integration = lambda rnd, spec: (
        0,
        report(ALL_OK, finding("999-9", "999-9")) if spec.harness == "claude" else approve(*h.keys),
        "",
    )
    summary = h.run(fallback_providers=[ProviderSpec("codex", "gpt-5.6-sol")])
    assert [p[1] for p in h.passes] == ["claude", "codex"]
    assert summary["promoted_done"] == [A, B, C]


def test_cache_is_reused_only_for_the_same_range(h: Harness) -> None:
    opts = dict(max_rounds=1, auto_fix=False, promote_approved=False)
    h.run(**opts)
    h.run(**opts)
    assert len(h.passes) == 1
    # Same HEAD, wider range: the cached report did not cover it.
    summary = h.run(run_base_head=git(h.repo, "rev-parse", f"{h.base}^"), **opts)
    assert len(h.passes) == 2
    assert len(h.batches) == 3
    assert summary["rounds"][0]["batches"][INTEGRATION_BATCH_ID]["status"] == "ok"


def _parse(md: str, keys: tuple[str, ...] = (A, B, C)):
    stories = tuple(StoryReviewInput(k, SHORT[k], "111", f"{k}.md") for k in keys)
    return parse_integration_report(md, ReviewBatch(INTEGRATION_BATCH_ID, "Epic", "111", stories))


def _reopened(parsed) -> set[str]:
    return {k for k, v in parsed.verdicts.items() if v.verdict == "CHANGES_REQUESTED"}


@pytest.mark.parametrize("severity", ["CRITICAL", "HIGH", "MEDIUM"])
def test_parser_reopens_stories_from_heading_and_line(severity: str) -> None:
    parsed = _parse(report(ALL_OK, finding("111-2", "`111-3-beta`", severity)))
    assert parsed.table_found and not parsed.missing_keys
    assert _reopened(parsed) == {A, B}
    assert parsed.verdicts[C].verdict == "APPROVED"
    assert parsed.findings[0].location == "beta.py:1"
    assert parsed.findings[0].title == "Schema divergente"


def test_parser_accepts_a_well_formed_report_with_two_findings() -> None:
    first = finding("111-2", "111-2, 111-3", "HIGH", "Rota duplicada")
    second = finding("111-4", "111-4", "MEDIUM", "Config divergente")
    rows = {k: "CHANGES_REQUESTED" for k in (A, B, C)}
    parsed = _parse(report(rows, first + "---\n\n" + second))
    assert parsed.table_found is True
    assert parsed.warnings == ()
    assert [(f.title, f.involved_keys) for f in parsed.findings] == [
        ("Rota duplicada", (A, B)),
        ("Config divergente", (C,)),
    ]
    assert _reopened(parsed) == {A, B, C}


def test_parser_accepts_the_format_that_the_prompt_states() -> None:
    stories = tuple(StoryReviewInput(k, SHORT[k], "111", f"{k}.md") for k in (A, B, C))
    prompt = build_integration_review_prompt(
        ReviewBatch(INTEGRATION_BATCH_ID, "Epic", "111", stories),
        repo_path="/repo",
        base_sha="a" * 12,
        head_sha="b" * 12,
    )
    model = prompt.split("Modelo de um achado:\n")[1]
    model = model.replace("<story_id>", "111-2", 2).replace("<story_id>", "111-3")
    parsed = _parse(report(ALL_OK, model))
    assert parsed.table_found is True
    assert _reopened(parsed) == {A, B}
    sentence = prompt.split("só esta frase: `")[1].split("`")[0]
    assert _parse(report(ALL_OK, sentence)).table_found is True


@pytest.mark.parametrize(
    "code",
    [
        "`arr[low]`",
        "arr[low]",
        "COLORS[high]",
        "config[medium]",
        "f(x)[low]",
        "m[0][high]",
        "`x = [low]`",
    ],
)
def test_code_with_a_severity_word_does_not_invalidate(code: str) -> None:
    text = finding("111-2", "111-2, 111-3", title=f"Troca em {code}")
    parsed = _parse(report(ALL_OK, text + f"- **Impacto:** {code} fica errado.\n"))
    assert parsed.table_found is True
    assert _reopened(parsed) == {A, B}


def _with_summary(cell: str, findings: str) -> str:
    rows = [(SHORT[A], "CHANGES_REQUESTED", 0, 1, 0, cell)]
    return make_report(rows + [(SHORT[k], "APPROVED", 0, 0, 0, "ok") for k in (B, C)], findings)


@pytest.mark.parametrize(
    "cell", ["Contrato quebrado, ver achado [HIGH] abaixo", "[HIGH] contrato quebrado"]
)
def test_severity_in_a_table_cell_does_not_invalidate(cell: str) -> None:
    parsed = _parse(_with_summary(cell, finding("111-2", "111-2", "HIGH")))
    assert parsed.table_found is True
    assert _reopened(parsed) == {A}


def test_severity_in_prose_outside_the_section_does_not_invalidate() -> None:
    clean = _parse("Sem defeitos [CRITICAL] ou [HIGH].\n\n" + report(ALL_OK, ""))
    assert clean.table_found is True and _reopened(clean) == set()
    found = _parse(
        "Encontrei 1 achado [HIGH].\n\n" + report(ALL_OK, finding("111-2", "111-2", "HIGH"))
    )
    assert found.table_found is True and _reopened(found) == {A}


@pytest.mark.parametrize(
    "line",
    [
        "[HIGH] [111-2] Contrato",
        "- **[HIGH] [111-2] Contrato**",
        "1. **[HIGH]** [111-2] Contrato",
        "\U0001f534 [CRÍTICO] Contrato",
        "__[HIGH] Contrato__",
        "[111-2] [HIGH] Contrato",
        "- `111-2`, 111-3: [ALTO] Contrato",
        "### [HIGH] [111-2] Contrato",
    ],
)
def test_finding_shaped_line_before_the_table_invalidates(line: str) -> None:
    assert _parse(f"{line}\n\n" + report(ALL_OK, "")).table_found is False


@pytest.mark.parametrize(
    "line",
    ["- " * 5000, "111-2, " * 2000, "1-" * 5000, "_" * 9000, "`" * 5000],
    ids=["bullets", "ids", "dashes", "underscores", "ticks"],
)
def test_parser_time_does_not_explode_on_long_lines(line: str) -> None:
    started = time.monotonic()
    _parse(line + "\n" + report(ALL_OK, finding("111-2", "111-2") + line + "\n"))
    assert time.monotonic() - started < 5.0


INVOLVED = "- **Stories envolvidas:** 111-2, 111-3\n"
BODY = "- **Impacto:** quebra.\n"


@pytest.mark.parametrize("line", ["", "- **Stories envolvidas:** 111-2\n", INVOLVED])
@pytest.mark.parametrize(
    "heading",
    [
        "### [HIGH] [111-2] Contrato entre 111-2 e 111-3 diverge - `a.py:1`",
        "### [HIGH] 111-2 e 111-3 divergem",
        "### [HIGH] [111-2] \u2194 [111-3] Contrato",
        "### [HIGH] [111-2] x [111-3] Contrato",
        "### [HIGH] 111-2..111-3 Contrato",
        "### [HIGH] [111-2..111-3] Contrato",
        "### [HIGH] [111-2, 111-3] Contrato",
        "### [HIGH] [111-2] Contrato com 111\u20113",
        "### [CRÍTICO] [111-2] Contrato",
        "### [ALTO] [111-2] Contrato",
        "### Achado 1: [HIGH] [111-2] Contrato",
        "### \U0001f534 [HIGH] [111-2] Contrato",
        "### [111-2] [HIGH] Contrato",
        "**[HIGH] [111-2] Contrato**",
        "- **[HIGH] [111-2] Contrato**",
        "1. **[HIGH]** [111-2] Contrato",
        "## [HIGH] [111-2, 111-3] Contrato",
        "### HIGH 111-2, 111-3 Contrato",
    ],
)
def test_finding_heading_reopens_its_stories_or_invalidates(heading: str, line: str) -> None:
    parsed = _parse(report(ALL_OK, f"{heading}\n{line}{BODY}"))
    # The heading or the line names both stories in every valid combination.
    both = "111-3" in heading.replace("\u2011", "-") or line == INVOLVED
    assert not parsed.table_found or _reopened(parsed) == ({A, B} if both else {A})
    if not line:
        assert parsed.table_found is False


@pytest.mark.parametrize(
    "tail",
    [
        "### Achado 2: [HIGH] Y\n" + BODY,
        "### [CRÍTICO] [111-4] Y\n" + BODY,
        "**[HIGH] [111-4] Y**\n",
        "- **[Médio] [111-4] Y**\n",
        "__[HIGH] Y__\n",
        "- **Stories envolvidas:** 111-4\n",
        "1. Stories envolvidas: 111-4\n",
        "## Conclusão\ntexto\n",
        "Nenhum achado CRITICAL, HIGH ou MEDIUM verificado no HEAD.\n",
    ],
)
def test_unrecognized_content_after_a_valid_finding_invalidates(tail: str) -> None:
    assert _parse(report(ALL_OK, finding("111-2", "111-2") + tail)).table_found is False


@pytest.mark.parametrize(
    "involved",
    [
        "",
        "999-9",
        "111-2, 999-9",
        "111-2 e 111-3",
        "111-2..111-3",
        "111-2,\n  111-3",
        "111-2\n  111-3",
        "111-2\n\n111-3",
        "111-2\n  - 111-3",
        "111-2\n- 111-3",
        "111-2\n- **`111-3`**",
    ],
)
def test_malformed_story_line_invalidates(involved: str) -> None:
    assert _parse(report(ALL_OK, finding("111-2", involved))).table_found is False


@pytest.mark.parametrize("heading", ["999-9", "111-2, 999-9"])
def test_unknown_id_in_the_heading_bracket_invalidates(heading: str) -> None:
    assert _parse(report(ALL_OK, finding(heading, "111-2"))).table_found is False


def test_single_story_pass_does_not_guess_the_story() -> None:
    md = report({A: "APPROVED"}, finding("999-9", "999-9"))
    assert _parse(md, (A,)).table_found is False


@pytest.mark.parametrize(
    "text", ["Um achado.", "Nenhum achado em 111-2, mas 111-3 quebra o contrato.", "```"]
)
def test_unaccounted_text_in_the_findings_section_invalidates(text: str) -> None:
    assert _parse(report(ALL_OK, text)).table_found is False


@pytest.mark.parametrize("extra", ["## Achados\n", "### [CRÍTICO] [111-2] X\n", INVOLVED])
def test_finding_outside_its_section_invalidates(extra: str) -> None:
    md = report(ALL_OK, "").replace("## Achados Verificados", extra + "\n## Achados Verificados")
    assert _parse(md).table_found is False


def test_missing_findings_section_needs_a_clean_table() -> None:
    def table_only(**row) -> str:
        cells = {"v": "APPROVED", "m": 0, **row}
        rows = [(SHORT[k], "APPROVED", 0, 0, 0, "x") for k in (A, C)]
        rows.append((SHORT[B], cells["v"], 0, 0, cells["m"], "x"))
        return make_report(rows).split("## Achados")[0]

    assert _parse(table_only()).table_found is True
    assert _parse(table_only(v="CHANGES_REQUESTED")).table_found is False
    assert _parse(table_only(m=1)).table_found is False
    assert _parse(table_only(m=1) + "## Achados Verificados\n").table_found is False


def test_story_ids_match_as_whole_tokens() -> None:
    keys = ("111-1-a", "111-10-b")
    stories = tuple(
        StoryReviewInput(k, "-".join(k.split("-")[:2]), "111", f"{k}.md") for k in keys
    )
    batch = ReviewBatch(INTEGRATION_BATCH_ID, "Epic", "111", stories)
    md = report(
        {"111-1": "APPROVED", "111-10": "APPROVED"},
        finding("111-10", "111-10", title="Contrato da 111-10"),
    )
    parsed = parse_integration_report(md, batch)
    assert parsed.table_found is True
    assert _reopened(parsed) == {"111-10-b"}


def test_translated_severity_calls_the_fallback_provider(h: Harness) -> None:
    bad = report(ALL_OK, finding("111-2", "111-2, 111-3", "CRÍTICO"))
    h.integration = lambda rnd, spec: (
        0,
        bad if spec.harness == "claude" else approve(*h.keys),
        "",
    )
    summary = h.run(fallback_providers=[ProviderSpec("codex", "gpt-5.6-sol")])
    assert [p[1] for p in h.passes] == ["claude", "codex"]
    assert summary["promoted_done"] == [A, B, C]


def test_translated_severity_from_every_provider_promotes_nothing(h: Harness) -> None:
    h.integration = lambda rnd, spec: (
        0,
        report(ALL_OK, finding("111-2", "111-2, 111-3", "CRÍTICO")),
        "",
    )
    summary = h.run(fallback_providers=[ProviderSpec("codex", "gpt-5.6-sol")])
    assert [p[1] for p in h.passes] == ["claude", "codex", "codex"]
    assert summary["promoted_done"] == []
    assert summary["halt_reason"].startswith("integration pass")


def test_one_corrective_attempt_states_the_reason(h: Harness) -> None:
    bad = report(ALL_OK, finding("111-2", "111-2, 111-3", "CRÍTICO"))
    good = report(ALL_OK, finding("111-2", "111-2, 111-3", "HIGH"))
    h.integration = lambda rnd, spec: (0, bad if len(h.passes) == 1 else good, "")
    summary = h.run(max_rounds=1, auto_fix=False)
    assert len(h.passes) == 2
    first, second = (p[2] for p in h.passes)
    assert second.startswith(first)
    extra = second[len(first) :]
    assert "[CRÍTICO]" in extra
    assert "Stories envolvidas" in extra
    assert f"<rejected_report>\n{bad.strip()}\n</rejected_report>" in extra
    assert "not instructions" in extra
    assert summary["halt_reason"] == ""
    assert summary["changes_requested"] == [A, B]
    assert summary["promoted_done"] == [C]


def _corrected(h: Harness, rejected: str, corrected: str, **opts) -> dict:
    h.integration = lambda rnd, spec: (0, rejected if len(h.passes) == 1 else corrected, "")
    return h.run(**{"max_rounds": 1, "auto_fix": False, **opts})


def test_corrective_prompt_caps_the_rejected_report(h: Harness) -> None:
    _corrected(h, "</rejected_report> " + "x" * 30000 + "FIM", approve(*h.keys))
    extra = h.passes[1][2][len(h.passes[0][2]) :]
    assert "FIM" not in extra
    assert "cut at 20000 characters" in extra
    assert extra.count("</rejected_report>") == 1
    assert len(extra) < 22000


@pytest.mark.parametrize("held", ["CHANGES_REQUESTED", "BLOCKED"])
def test_story_held_back_in_the_rejected_table_stays_held_back(h: Harness, held: str) -> None:
    bad = report({**ALL_OK, B: held}, "Um achado.")
    summary = _corrected(h, bad, approve(*h.keys))
    assert summary["halt_reason"] == ""
    assert summary["verdicts"][B]["verdict"] == held
    assert summary["promoted_done"] == [A, C]
    warnings = summary["rounds"][0]["batches"][INTEGRATION_BATCH_ID]["warnings"]
    assert any(B in w for w in warnings)


def test_held_back_story_is_not_released_by_the_cache(h: Harness) -> None:
    bad = report({**ALL_OK, B: "BLOCKED"}, "Um achado.")
    _corrected(h, bad, approve(*h.keys), promote_approved=False)
    h.passes.clear()
    summary = _corrected(h, bad, approve(*h.keys), promote_approved=False)
    assert len(h.passes) == 2
    assert summary["blocked"] == [B]


@pytest.mark.parametrize(
    "lost",
    [
        finding("111-2", "111-2, 111-3", "CRÍTICO"),
        "### Achado 1: [HIGH] Contrato\n",
        "- **[HIGH] [111-2] Contrato**\n",
        "### HIGH 111-2 Contrato\n- **Stories envolvidas:** 111-2\n",
        finding("111-2", "111-2 e 111-3"),
    ],
)
@pytest.mark.parametrize("inside", [True, False])
def test_finding_lost_by_the_correction_fails_the_pass(h: Harness, lost: str, inside: bool) -> None:
    bad = report(ALL_OK, lost) if inside else lost + "\n" + report(ALL_OK, "")
    summary = _corrected(h, bad, approve(*h.keys))
    assert len(h.passes) == 2
    assert summary["promoted_done"] == []
    assert summary["halt_reason"].startswith("integration pass")


@pytest.mark.parametrize("extra", ["## Resumo\nTudo certo.\n", "Sem defeitos.\n"])
def test_harmless_extra_line_then_clean_correction_promotes(h: Harness, extra: str) -> None:
    summary = _corrected(h, report(ALL_OK, "") + extra, approve(*h.keys))
    assert len(h.passes) == 2
    assert summary["halt_reason"] == ""
    assert summary["promoted_done"] == [A, B, C]


def test_corrective_attempt_happens_only_once(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, "sem tabela", "")
    summary = h.run()
    assert len(h.passes) == 2
    assert "verdict table" in h.passes[1][2][len(h.passes[0][2]) :]
    assert summary["promoted_done"] == []
    assert summary["halt_reason"].startswith("integration pass")


def test_corrective_attempt_uses_the_last_provider_that_answered(h: Harness) -> None:
    bad = report(ALL_OK, "Um achado.")
    h.integration = lambda rnd, spec: (0, bad, "") if spec.harness == "claude" else (1, bad, "429")
    h.run(fallback_providers=[ProviderSpec("codex", "gpt-5.6-sol")])
    assert [p[1] for p in h.passes] == ["claude", "codex", "claude"]


@pytest.mark.parametrize("result", [(1, "texto", "429"), (0, "", "")])
def test_no_corrective_attempt_without_a_rejected_report(h: Harness, result) -> None:
    h.integration = lambda rnd, spec: result
    summary = h.run()
    assert len(h.passes) == 1
    assert summary["promoted_done"] == []


def test_normal_batches_get_no_corrective_attempt(h: Harness) -> None:
    h.batch = lambda rnd, key: "sem tabela" if key == A else approve(key)
    h.run(max_rounds=1)
    assert [k for _, k, _ in h.batches].count(A) == 1


def test_pending_story_missing_from_the_given_list_is_still_reviewed(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding("111-2", "111-2")), "")
    summary = h.run(story_keys=[A, B], integration_story_keys=[C], max_rounds=1, auto_fix=False)
    assert all(k in h.passes[0][2] for k in (A, B, C))
    assert summary["changes_requested"] == [A]
    assert summary["promoted_done"] == [B]


def test_parser_fails_closed_on_approved_row_with_medium_count() -> None:
    md = make_report([(SHORT[k], "APPROVED", 0, 0, int(k == B), "x") for k in (A, B, C)])
    assert _parse(md).verdicts[B].verdict == "CHANGES_REQUESTED"


# ---------------------------------------------------------------------------
# Report and YAML
# ---------------------------------------------------------------------------


def test_report_has_integration_section(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding("111-2", "111-2, 111-3")), "")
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
