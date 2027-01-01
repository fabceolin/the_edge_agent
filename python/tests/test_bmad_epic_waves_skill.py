"""The shared bmad-epic-waves skill and the migration guide of the JS workflow."""

from __future__ import annotations

import json
import re
import subprocess
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SKILL = ROOT / "examples" / "skills" / "bmad-epic-waves" / "SKILL.md"
MIGRATION = ROOT / "docs" / "guides" / "bmad-epic-waves-js-migration.md"

JS_ARGUMENTS = (
    "repoPath epic epics deps devModel reviewModel maxReviewCycles autoAccept autoModel modelTiers "
    "storyOverrides testDesign testDesignFloors skillsDir autoCreateStories stopAfterPrep dryRun "
    "onlyWave onlyStories maxParallelStories stopOnWaveFailure reprocessDone runRetrospective "
    "flipEpicStatus targetBranch"
).split()


def _split_frontmatter() -> tuple[dict, str]:
    _, frontmatter, body = SKILL.read_text(encoding="utf-8").split("---\n", 2)
    return yaml.safe_load(frontmatter), body


def _inputs(text: str) -> list[dict]:
    found = re.findall(r"--input '([^']*)'", text)
    assert len(found) == text.count("--input '")
    return [json.loads(raw) for raw in found]


def test_skill_is_the_only_tracked_copy() -> None:
    listed = subprocess.run(
        ["git", "ls-files"], cwd=ROOT, capture_output=True, text=True, check=False
    )
    if listed.returncode != 0:
        pytest.skip("not a git checkout")
    copies = [p for p in listed.stdout.splitlines() if p.endswith("bmad-epic-waves/SKILL.md")]
    assert copies == ["examples/skills/bmad-epic-waves/SKILL.md"]


def test_skill_serves_every_harness() -> None:
    frontmatter, body = _split_frontmatter()
    assert set(frontmatter) == {"name", "description"}
    for harness in ("claude", "codex", "agy", "pi"):
        assert re.search(rf"\b{harness}\b", body), harness
    assert "ln -s" in body


def test_approved_run_example_uses_the_default_review_policy() -> None:
    _, body = _split_frontmatter()
    assert _inputs(body)
    approved = _inputs(body.split("For an approved mutating run", 1)[1])[0]
    assert "max_review_cycles" not in approved
    assert "review_mode" not in approved
    assert not approved.get("dry_run")


def test_migration_table_covers_every_js_argument() -> None:
    rows = [line for line in MIGRATION.read_text(encoding="utf-8").splitlines() if line.startswith("|")]
    first_cells = " ".join(row.split("|")[1] for row in rows)
    missing = [name for name in JS_ARGUMENTS if f"`{name}`" not in first_cells]
    assert not missing


def test_documented_exit_flag_matches_the_cli_and_the_workflow() -> None:
    from the_edge_agent.cli import check_fail_on_state, parse_fail_on_state
    from test_bmad_epic_waves_batch_review import run_node

    conditions = parse_fail_on_state(["final_status=incomplete"])
    assert check_fail_on_state(run_node("bmad-epic-waves", "summary", {}), conditions)
    for doc in (SKILL, ROOT / "docs" / "guides" / "bmad-epic-waves-batch-review.md"):
        assert "--fail-on-state 'final_status=incomplete'" in doc.read_text(encoding="utf-8")
