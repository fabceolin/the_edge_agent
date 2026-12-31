"""A defective story must not be approved, and a finding must not disappear.

Every test uses a real git repository. The reviewers are stubs.
"""

from __future__ import annotations

from pathlib import Path

import pytest

from the_edge_agent import bmad_epic_waves_batch_review as mod
from the_edge_agent.bmad_epic_waves_batch_review import (
    INTEGRATION_BATCH_ID,
    ReviewBatch,
    StoryReviewInput,
    parse_batch_review_report,
)

from test_bmad_epic_waves_batch_review import git, make_report
from test_bmad_epic_waves_integration_pass import (
    ALL_OK,
    CODEX,
    SHORT,
    A,
    B,
    C,
    Harness,
    approve,
    finding,
    report,
)


@pytest.fixture
def h(tmp_path: Path) -> Harness:
    return Harness(tmp_path)


# ---------------------------------------------------------------------------
# Reports of a round that changed the tree
# ---------------------------------------------------------------------------

ONE_ROUND = dict(max_rounds=1, auto_fix=False)


@pytest.mark.parametrize("who", ["batch", "integration"])
def test_halted_round_calls_every_reviewer_again(h: Harness, who: str) -> None:
    good_batch, good_pass = h.batch, h.integration

    def edit() -> None:
        (h.repo / "alpha.py").write_text("A = 999\n", encoding="utf-8")

    if who == "batch":
        h.batch = lambda rnd, key: (edit(), good_batch(rnd, key))[1]
    else:
        h.integration = lambda rnd, spec: (edit(), good_pass(rnd, spec))[1]
    halted = h.run(**ONE_ROUND)
    assert "mutated" in halted["halt_reason"] and halted["promoted_done"] == []
    kept = sorted(p.name for p in (h.out / "round-1").glob("*.rejected.md"))
    assert len(kept) == 4 and f"{INTEGRATION_BATCH_ID}.rejected.md" in kept
    git(h.repo, "checkout", "--", "alpha.py")
    h.batches.clear()
    h.passes.clear()
    h.batch, h.integration = good_batch, good_pass
    assert sorted(h.run(**ONE_ROUND)["promoted_done"]) == [A, B, C]
    assert (len(h.batches), len(h.passes)) == (3, 1)


def test_mutation_also_discards_the_reports_reused_in_that_round(h: Harness) -> None:
    h.integration = lambda rnd, spec: (1, "", "429")
    h.run(**ONE_ROUND)

    def naughty(rnd, spec):
        (h.repo / "alpha.py").write_text("A = 999\n", encoding="utf-8")
        return 0, report(ALL_OK), ""

    h.integration = naughty
    h.run(**ONE_ROUND)
    assert len(h.batches) == 3  # reused by the second run
    git(h.repo, "checkout", "--", "alpha.py")
    h.integration = lambda rnd, spec: (0, report(ALL_OK), "")
    h.run(**ONE_ROUND)
    assert len(h.batches) == 6


def test_death_before_the_tree_check_leaves_no_reusable_report(h: Harness, monkeypatch) -> None:
    good = h.batch

    def naughty(rnd, key):
        (h.repo / "alpha.py").write_text("A = 999\n", encoding="utf-8")
        return good(rnd, key)

    def die(*args):
        raise KeyboardInterrupt

    h.batch = naughty
    with monkeypatch.context() as patch:
        patch.setattr(mod, "tree_mutated", die)
        with pytest.raises(KeyboardInterrupt):
            h.run(**ONE_ROUND)
    git(h.repo, "checkout", "--", "alpha.py")
    h.batches.clear()
    h.passes.clear()
    h.batch = good
    h.run(**ONE_ROUND)
    assert (len(h.batches), len(h.passes)) == (3, 1)
    assert (h.out / "round-1" / f"{INTEGRATION_BATCH_ID}.interrupted.md").is_file()


def test_report_of_an_older_version_is_not_reused(h: Harness) -> None:
    h.run(**ONE_ROUND, promote_approved=False)
    for path in (h.out / "round-1").glob("*.md"):
        path.write_text(path.read_text(encoding="utf-8").replace(" tree=unchanged", ""), encoding="utf-8")
    h.run(**ONE_ROUND, promote_approved=False)
    assert (len(h.batches), len(h.passes)) == (6, 2)


# ---------------------------------------------------------------------------
# A rejected batch can be reviewed again at the same HEAD
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("verdict", ["BLOCKED", "CHANGES_REQUESTED"])
def test_only_the_rejected_batch_is_reviewed_again(h: Harness, verdict: str) -> None:
    options = dict(**ONE_ROUND, promote_approved=False)
    h.batch = lambda rnd, key: (
        make_report([(SHORT[key], verdict, 0, 0, 0, "x")]) if key == A else approve(key)
    )
    h.run(**options)
    h.batches.clear()
    h.batch = lambda rnd, key: approve(key)
    summary = h.run(**options)
    assert [key for _, key, _ in h.batches] == [A]
    assert summary["approved"] == [A, B, C]


def test_rejecting_pass_runs_again_and_approved_batches_do_not(h: Harness) -> None:
    h.integration = lambda rnd, spec: (0, report(ALL_OK, finding(A, B)), "")
    options = dict(**ONE_ROUND, promote_approved=False)
    h.run(**options)
    h.run(**options)
    assert (len(h.batches), len(h.passes)) == (3, 2)


# ---------------------------------------------------------------------------
# Findings are never lost
# ---------------------------------------------------------------------------

BATCH = ReviewBatch(
    "B01-epic-111", "Epic 111", "111",
    tuple(StoryReviewInput(k, SHORT[k], "111", f"{k}.md") for k in (A, B)),
)
OK_ROWS = [(SHORT[A], "APPROVED", 0, 0, 0, "ok"), (SHORT[B], "APPROVED", 0, 0, 0, "ok")]
GOOD = "### [MEDIUM] [111-2] Falta teste — `alpha.py:1`\n- **Prova no HEAD:** `A = 1`\n"


def parse(findings: str, medium: int = 0):
    rows = [(SHORT[A], "APPROVED", 0, 0, medium, "ok"), OK_ROWS[1]]
    return parse_batch_review_report(make_report(rows, findings), BATCH)


@pytest.mark.parametrize("line", [
    "### 1. [HIGH] [111-2] Vazamento — `alpha.py:1`",
    "### **[HIGH]** [111-2] Vazamento",
    "### [HIGH] [111-2, 111-3] Vazamento",
    "### [HIGH] [999-9] Story desconhecida",
    "### [ALTO] [111-2] Vazamento",
    "### 2. HIGH: Vazamento",
    "### Achado 1: [HIGH] Vazamento",
    "### CRÍTICO: Vazamento",
    "### 111-2: HIGH — Vazamento",
    "### HIGH Vazamento de segredo",
    "**HIGH** — Vazamento",
    "**ALTO:** Vazamento",
    "- HIGH: Vazamento",
    "- **[111-2 HIGH, vazamento]** O segredo vai para o log.",
    "- Médio - Vazamento",
    "- HIGH: Nenhum lock protege a fila",
    "- HIGH: No tenant check",
    "| [HIGH] Vazamento | aberto |",
    # Not fixed, or only a part of it.
    "**[HIGH] [111-2] Vazamento — NÃO CORRIGIDO.**",
    "**[HIGH] [111-2] Vazamento — not fixed.**",
    "**[HIGH] [111-2] Vazamento — not yet resolved**",
    "**[HIGH] [111-2] Vazamento — PARCIALMENTE CORRIGIDO.**",
    "**[HIGH] [111-2] Vazamento — FIXED only in the API path.**",
    "**[HIGH] [111-2] Vazamento — CORRIGIDO na API, mas ainda aberto na CLI.**",
    "**[HIGH] [111-2] Vazamento — a ser corrigido**",
    "**[HIGH] [111-2] Erro já corrigido volta a ocorrer**",
    "- [HIGH] [111-2] Timeout: fixed value ignores the setting",
    "#### [HIGH] [111-2] Vazamento",
    "## [HIGH] [111-2] Vazamento",
    "**[HIGH] [111-2] Vazamento** (`alpha.py:1`)",
    "- [HIGH] [111-2] Vazamento",
    "- **[CRITICAL]** [111-2] Vazamento",
    "1. [MEDIUM] [111-2] Vazamento",
    "[HIGH] [111-2] Vazamento",
])
@pytest.mark.parametrize("before", ["", GOOD, GOOD + "```python\nA = 1\n"])
def test_finding_that_cannot_be_read_makes_the_answer_invalid(line: str, before: str) -> None:
    parsed = parse(f"{before}{line}\n- **Impacto:** x\n")
    assert not parsed.is_valid
    assert any("unreadable finding" in w for w in parsed.warnings)


@pytest.mark.parametrize("text, count", [
    ("", 0),
    ("Nenhum achado CRITICAL, HIGH ou MEDIUM verificado no HEAD.", 0),
    ("### Nenhum achado CRITICAL, HIGH ou MEDIUM verificado no HEAD.", 0),
    (GOOD, 1),
    (GOOD + "#### Impacto\nA leitura falha.\n### Correção cirúrgica\nTrocar.\n", 1),
    (GOOD + "```markdown\n### Section\n- [HIGH] x\n## Title\n```\nFim.\n\n" + GOOD, 2),
    (GOOD + "    ### comentário citado\n", 1),
    (GOOD + "A linha `### [HIGH] x` está no arquivo.\n> ### [HIGH] citado\n", 1),
    (GOOD + "- **Impacto:** o log mostra [HIGH] sem contexto.\n- **HIGH** é o nível do log.\n", 1),
    ("### CRITICAL 111-3 Sem colchetes — `beta.py:2`\nx\n", 1),
    # Notes and recaps of fixed findings, in the shapes of real answers.
    ("### Verification of prior findings at HEAD `abc1234`\nAll good.\n", 0),
    ("### Notas de verificação (sem achado, para rastreabilidade)\n- `alpha.py:1` lido.\n", 0),
    ("### Verification of the prior HIGH — CONFIRMED FIXED\n### Other checks (no defect)\n", 0),
    ("### Prior finding verification — [HIGH] [111-2] Segredo no log\nFixed in `alpha.py:1`.\n", 0),
    ("### Problema antigo da story 111-2\nNão existe mais.\n", 0),
    ("### High availability checked at HEAD\nNo defect.\n", 0),
    ("**[HIGH] [111-2] Segredo no log — CORRIGIDO.** O filtro ainda roda antes do log.\n", 0),
    ("**[HIGH] [111-2] Segredo no `log`** — CORRIGIDO.\n", 0),
    ("- **[HIGH] Segredo no log: corrigido.**\n- **[MEDIUM] Teste ausente: resolvido.**\n", 0),
    ("- **[111-2 HIGH, segredo no `log`]** — Fixed at `alpha.py:1`.\n", 0),
    ("- **[111-2 MEDIUM, teste ausente]** — Addressed. The test now runs.\n", 0),
    ("- ✅ [HIGH] [111-2] Segredo no log (RESOLVED)\n", 0),
    ("| [HIGH] Segredo no log | CORRIGIDO | `alpha.py:1` |\n", 0),
    ("**Conferido:** nada muda.\n- Alta carga não muda o resultado.\n", 0),
    ("- CRITICAL: 0\n- HIGH: nenhum\n- MEDIUM: no findings\n", 0),
    (GOOD + "### Observações sem severidade\n- **HIGH** é o nível do log.\n", 1),
])
def test_ordinary_reports_stay_valid(text: str, count: int) -> None:
    parsed = parse(text, medium=text.count(GOOD))
    assert parsed.is_valid, parsed.warnings
    assert len(parsed.findings) == count


@pytest.mark.parametrize("text", [
    "Há um vazamento em `alpha.py:1`, descrito só em texto.",
    "| HIGH | Vazamento |",
    "**Problema:** vazamento\n- Severidade: média",
])
@pytest.mark.parametrize("verdict, medium", [("APPROVED", 1), ("CHANGES_REQUESTED", 1), ("BLOCKED", 1)])
def test_table_with_more_findings_than_the_text_is_invalid(text, verdict, medium) -> None:
    rows = [(SHORT[A], verdict, 0, 0, medium, "x"), OK_ROWS[1]]
    parsed = parse_batch_review_report(make_report(rows, text), BATCH)
    assert not parsed.is_valid
    assert any("111-2" in u and "1" in u for u in parsed.unread_findings)


@pytest.mark.parametrize("rows", [
    # The reviewer disagrees with its own severity, or did not count: no text is lost.
    [(SHORT[A], "CHANGES_REQUESTED", 0, 1, 0, "x"), OK_ROWS[1]],
    [(SHORT[A], "CHANGES_REQUESTED", 0, 0, 0, "x"), OK_ROWS[1]],
])
def test_loose_count_without_a_lost_finding_stays_valid(rows) -> None:
    parsed = parse_batch_review_report(make_report(rows, GOOD), BATCH)
    assert parsed.is_valid and len(parsed.findings) == 1


def test_whole_answer_inside_a_fence_is_still_read() -> None:
    text = "```markdown\n" + make_report(OK_ROWS, GOOD) + "```\n"
    parsed = parse_batch_review_report(text, BATCH)
    assert parsed.is_valid and len(parsed.findings) == 1


@pytest.mark.parametrize("heading", ["## Achados", "## Achados Verificados", "## Findings"])
def test_blocking_finding_overrides_an_approved_row(heading: str) -> None:
    text = make_report(OK_ROWS, "### [HIGH] [111-3] Vazamento — `beta.py:1`\nx")
    parsed = parse_batch_review_report(text.replace("## Achados Verificados", heading), BATCH)
    assert parsed.is_valid and not parsed.is_clean
    assert parsed.verdicts[B].verdict == "CHANGES_REQUESTED"
    assert parsed.verdicts[A].verdict == "APPROVED"


UNREAD = "### 1. [HIGH] [111-2] Vazamento — `alpha.py:1`\n- **Prova no HEAD:** x"


def test_unreadable_finding_uses_the_next_provider(h: Harness) -> None:
    answers = iter([
        make_report([(SHORT[A], "APPROVED", 0, 0, 0, "ok")], UNREAD),
        make_report([(SHORT[A], "CHANGES_REQUESTED", 0, 1, 0, "x")], UNREAD.replace("1. ", "")),
    ])
    h.batch = lambda rnd, key: next(answers)
    summary = h.run(
        story_keys=[A], integration_pass=False, fallback_providers=[CODEX], **ONE_ROUND
    )
    assert summary["changes_requested"] == [A] and summary["promoted_done"] == []
    assert summary["verdicts"][A]["provider"] == "codex"
    assert [f["title"] for f in summary["open_findings"]] == ["Vazamento"]


def test_unreadable_finding_of_the_only_provider_is_reported(h: Harness) -> None:
    h.batch = lambda rnd, key: make_report([(SHORT[A], "APPROVED", 0, 0, 0, "ok")], UNREAD)
    summary = h.run(story_keys=[A], integration_pass=False, **ONE_ROUND)
    assert summary["errored"] == [A] and summary["promoted_done"] == []
    text = Path(summary["report_path"]).read_text(encoding="utf-8")
    assert "## Lotes sem Resposta Válida" in text and "1. [HIGH] [111-2] Vazamento" in text
    assert list((h.out / "round-1").glob("B01-*.out"))


PRIOR_SECTION = "## Verificação dos Achados Anteriores"


@pytest.mark.parametrize("place", ["findings section", "own section"])
def test_second_round_with_verification_notes_promotes(h: Harness, place: str) -> None:
    notes = "### Verificação dos achados da rodada 1\n**[HIGH] [111-2] Segredo no log — CORRIGIDO.** `alpha.py:1`\n"
    if place == "own section":
        notes = f"Nenhum achado.\n\n{PRIOR_SECTION}\n\n- [111-2] Segredo no log: CORRIGIDO, `alpha.py:1`\n"

    def answer(rnd: int, key: str) -> str:
        if rnd == 1:
            return make_report([(SHORT[A], "CHANGES_REQUESTED", 0, 1, 0, "x")], "### [HIGH] [111-2] Segredo no log — `alpha.py:1`\nx")
        return make_report([(SHORT[A], "APPROVED", 0, 0, 0, "ok")], notes)

    h.batch = answer
    summary = h.run(story_keys=[A], integration_pass=False)
    assert summary["promoted_done"] == [A] and summary["errored"] == []
    first, second = (prompt for _, _, prompt in h.batches)
    assert PRIOR_SECTION not in first and PRIOR_SECTION in second
    assert second.index("## Achados Verificados") < second.index(PRIOR_SECTION)
    assert all("exatamente um achado aberto" in p for p in (first, second))


def test_halt_after_a_mutation_and_the_next_report_name_the_edit(h: Harness) -> None:
    good = h.batch

    def naughty(rnd, key):
        (h.repo / "alpha.py").write_text("A = 999\n", encoding="utf-8")
        return good(rnd, key)

    h.batch = naughty
    halted = h.run(**ONE_ROUND)
    assert "Discard or commit" in halted["halt_reason"] and "alpha.py" in halted["halt_reason"]
    assert halted["dirty_at_start"] == []
    assert "não commitados no início" not in Path(halted["report_path"]).read_text(encoding="utf-8")
    h.batch = good
    again = h.run(**ONE_ROUND)
    assert again["dirty_at_start"] == ["alpha.py"]
    line = next(l for l in Path(again["report_path"]).read_text(encoding="utf-8").splitlines()
                if "não commitados no início" in l)
    assert "`alpha.py`" in line


def test_report_lists_the_findings_of_an_approved_story(h: Harness) -> None:
    h.batch = lambda rnd, key: make_report(
        [(SHORT[key], "APPROVED", 0, 0, int(key == A), "ok")], GOOD if key == A else ""
    )
    summary = h.run(**ONE_ROUND)
    assert sorted(summary["promoted_done"]) == [A, B, C]
    assert summary["open_findings"] == []
    assert [f["title"] for f in summary["non_blocking_findings"]] == ["Falta teste"]
    text = Path(summary["report_path"]).read_text(encoding="utf-8")
    assert "## Achados que Não Bloquearam" in text and "Falta teste" in text
    assert "Nenhum achado CRITICAL, HIGH ou MEDIUM em aberto" not in text
