# Epic Waves Single Engine Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** One engine (the `tea` YAML) and one skill file run `bmad-epic-waves` from Claude Code, Codex, `agy` and `pi`, so the JS workflow can be removed.

**Architecture:** A pure scheduler class decides which DOT nodes start; the CLI only launches and polls tmux windows. The integration pass is one more review batch whose verdicts are kept apart and then combined with the per-story verdicts. Epic closure is computed in Python; the LLM only writes the retrospective text.

**Tech Stack:** Python 3.11, Typer, tmux, pytest, hypothesis 6.148.7 (already pinned in `python/setup.py` dev extras), PyYAML.

**Spec:** `docs/superpowers/specs/2026-12-30-epic-waves-single-engine-design.md`

## Global Constraints

- **Work in a separate git worktree.** `/home/ubuntu/src/the_edge_agent` is the live tool that `agy` and `codex` run. Put that checkout back on `main` first.
- The venv is an editable install of the live checkout. In the worktree, run tests as `cd <worktree>/python && PYTHONPATH=$PWD/src /home/ubuntu/src/the_edge_agent/.venv/bin/python -m pytest ...`. Before the first task, confirm that `the_edge_agent.__file__` resolves inside the worktree.
- `tea run --from-dot` keeps `--dot-schedule waves` and `--dot-stop-on-failure` as defaults. Existing `waves` tests pass unmodified.
- Do not change the stderr line formats `Completed:`, `Failed:`, `Dependency-blocked: <label> [id=<id>]`, `Nodes: N/M succeeded`. `run_waves` parses them.
- `dev_harness` default stays `agy`. `only_wave` behaviour does not change. The `flock` merge queue does not change.
- Fail closed: no silent fallback. A pass that cannot run is reported.
- Never use `git add .` or `git add -A`. Add files by name.
- Code comments and docs follow the language of the file they are in. Portuguese prose has no em dash or en dash.
- Kill only the tmux sessions that a test created, by their unique name.

## Review Focus

1. **Window names that share a prefix** (`s_1_1` and `s_1_10`): the short one finishing is detected at once. Pinned in Task 2.
2. **A node with no command in `ready` mode:** it counts as failed and its descendants follow the failure policy; the run does not hang. Pinned in Task 2.
3. **`max_review_cycles: 0`:** zero is a provided value, so the mode is `per_story`. Pinned in Task 4.
4. **The integration pass approves a story that its batch blocked:** the story stays `BLOCKED`. Pinned in Task 5.
5. **`epic-1` and `epic-11` in the same `sprint-status.yaml`:** stories of one never count for the other. Pinned in Task 7.

## File Structure

| File | Responsibility |
|---|---|
| `python/src/the_edge_agent/dot_scheduler.py` (new) | Pure scheduling decisions. No tmux, no I/O |
| `python/src/the_edge_agent/cli.py` | `--dot-schedule`, launch and poll |
| `python/src/the_edge_agent/bmad_epic_waves_policy.py` (new) | Review-mode defaults |
| `python/src/the_edge_agent/bmad_epic_waves_batch_review.py` | Integration pass, run metadata, CLI |
| `python/src/the_edge_agent/bmad_epic_waves_closure.py` (new) | Which epics close; status flip |
| `examples/workflows/bmad-epic-waves.yaml` | Wiring |
| `examples/skills/bmad-epic-waves/SKILL.md` | The only skill copy |
| `docs/guides/bmad-epic-waves-js-migration.md` (new) | JS argument table |

---

### Task 1: Pure DOT scheduler

**Files:**
- Create: `python/src/the_edge_agent/dot_scheduler.py`
- Test: `python/tests/test_dot_scheduler.py`

**Interfaces:**
- Produces:

```python
FailurePolicy = Literal["stop", "prune", "legacy"]

@dataclass(frozen=True)
class BlockedNode:
    node_id: str
    predecessors: tuple[str, ...]   # the unsafe ones only
    outcomes: tuple[str, ...]       # same order as predecessors

class ReadyScheduler:
    outcomes: dict[str, str]        # succeeded | failed | blocked | resume-skipped
    def __init__(self, levels: Sequence[Sequence[str]], predecessors: Mapping[str, Sequence[str]],
                 *, max_parallel: int, policy: FailurePolicy, skipped: Collection[str] = ()) -> None: ...
    def start_ready(self) -> list[str]            # nodes to launch now; marks them active
    def record(self, node_id: str, success: bool) -> None
    def take_blocked(self) -> list[BlockedNode]   # newly blocked since the last call
    def not_started(self) -> list[str]            # plan order; excludes blocked and skipped
    @property
    def finished(self) -> bool                    # nothing active and nothing can start
```

Semantics: `stop` starts nothing after the first failure. `prune` blocks every descendant of a failure, transitively. `legacy` treats a failed predecessor as finished. `max_parallel < 1` raises `ValueError`. `record` for a node that is not active raises `ValueError`.

- [ ] **Step 1: Write the failing tests**

```python
LEVELS = [["A", "B"], ["C", "D"]]
PREDS = {"A": [], "B": [], "C": ["A"], "D": ["B"]}

def make(policy="prune", max_parallel=4, levels=LEVELS, preds=PREDS, skipped=()):
    return ReadyScheduler(levels, preds, max_parallel=max_parallel, policy=policy, skipped=skipped)

def test_dependent_starts_while_unrelated_node_still_runs():
    s = make()
    assert s.start_ready() == ["A", "B"]
    s.record("A", True)
    assert s.start_ready() == ["C"]

def test_fifth_independent_node_takes_the_first_free_slot():
    s = make(levels=[list("ABCDE")], preds={k: [] for k in "ABCDE"})
    assert s.start_ready() == list("ABCD")
    s.record("C", True)
    assert s.start_ready() == ["E"]

def test_stop_policy_starts_nothing_after_a_failure():
    s = make("stop"); s.start_ready(); s.record("A", False)
    assert s.start_ready() == [] and not s.finished
    s.record("B", True)
    assert s.start_ready() == [] and s.finished
    assert s.not_started() == ["C", "D"]

def test_prune_policy_blocks_only_descendants_transitively():
    s = make(levels=LEVELS + [["E"]], preds={**PREDS, "E": ["C"]})
    s.start_ready(); s.record("A", False); s.record("B", True)
    assert s.start_ready() == ["D"]
    assert s.take_blocked() == [BlockedNode("C", ("A",), ("failed",)), BlockedNode("E", ("C",), ("blocked",))]
    assert s.take_blocked() == []

def test_legacy_policy_continues_past_a_failure():
    s = make("legacy"); s.start_ready(); s.record("A", False)
    assert s.start_ready() == ["C"]

def test_skipped_nodes_satisfy_dependencies():
    s = make(skipped=["A", "B"])
    assert s.start_ready() == ["C", "D"]
    assert s.outcomes["A"] == "resume-skipped"
```

Also add `test_rejects_invalid_max_parallel` and `test_record_rejects_inactive_node`, both with `pytest.raises(ValueError)`.

Property test `test_random_dags_respect_order_capacity_and_terminate` (hypothesis): draw up to 12 nodes with edges only from lower to higher index, `max_parallel` 1 to 5, a policy, and per-node success. Drive the scheduler, completing a randomly drawn active node each step. Assert at every step: active count never exceeds `max_parallel`; under `prune`, each started node has only `succeeded` predecessors; under `stop`, nothing starts after a failure. At the end: `finished` is true and each node is exactly one of run, blocked, not started.

- [ ] **Step 2: Run and confirm failure**

If `import hypothesis` fails, install the pinned dev dependency: `pip install hypothesis==6.148.7` in the venv.
Run: `pytest tests/test_dot_scheduler.py -q`. Expected: `ModuleNotFoundError: the_edge_agent.dot_scheduler`.

- [ ] **Step 3: Implement `ReadyScheduler` with the interface above.** Candidate order is the flattened `levels`.
- [ ] **Step 4: Run and confirm pass.** Same command. Expected: all pass.
- [ ] **Step 5: Commit** `feat(dot): add pure dependency-ready scheduler`

---

### Task 2: `--dot-schedule` in the CLI

**Files:**
- Modify: `python/src/the_edge_agent/cli.py:815-900` (options), `:1185-1545` (execution and summary)
- Modify: `docs/shared/cli-reference.md` (DOT section)
- Test: `python/tests/test_cli_dot_schedule.py`

**Interfaces:**
- Consumes: `ReadyScheduler`, `BlockedNode` from Task 1.
- Produces: `tea run --from-dot F --dot-schedule waves|ready`; module constant `DOT_POLL_INTERVAL = 5` in `cli.py`; stderr line `Not started: <label> [id=<id>]` in `ready` mode.

- [ ] **Step 1: Write the failing tests**

Use real tmux with a unique session per test (`tea-test-<uuid8>`), killed in teardown. Skip if tmux is missing. Patch `DOT_POLL_INTERVAL` to `0.1`. Node commands append `<id> start` and `<id> end` to a log file in `tmp_path`.

| Test | DOT and options | Assertion |
|---|---|---|
| `test_ready_starts_dependent_before_unrelated_slow_node_ends` | A quick, B `sleep 4`, A→C | `C start` precedes `B end` |
| `test_waves_remains_the_default` | same DOT, no option | `B end` precedes `C start` |
| `test_ready_failure_prunes_only_descendants` | A `false`, A→C, B→D, `--dot-dependency-safe-continue` | exit 1; D ran; C did not; output has `Dependency-blocked: C [id=C]` |
| `test_ready_stop_reports_not_started` | same DOT, default policy, `--dot-max-parallel 1` | exit 1; output has `Not started:` for each node that did not run |
| `test_ready_node_without_command_fails_and_prunes` | A has no command, A→C, safe-continue | exit 1; C blocked; no hang |
| `test_ready_detects_finish_of_prefix_named_window` | 11 independent nodes with the same label `s`, `--dot-max-parallel 11`; the second is quick, the eleventh sleeps 4 s; second→Z | `Z start` precedes the eleventh's end |
| `test_ready_honours_start_from` | A→C, `--dot-start-from C` | A does not run; C runs |
| `test_dry_run_prints_schedule` | `--dot-dry-run --dot-schedule ready` | output has `Schedule: ready` and the phases |
| `test_invalid_schedule_is_rejected` | `--dot-schedule fast` | non-zero exit; message names `waves` and `ready` |

- [ ] **Step 2: Run and confirm failure.** `pytest tests/test_cli_dot_schedule.py -q`. Expected: `No such option: --dot-schedule`.
- [ ] **Step 3: Extract two helpers from the current loop, with no behaviour change:** one that launches a node in a window, and one that polls active windows and returns finished nodes with their results. The `waves` loop calls both. Run `pytest tests/test_cli_dot_wave_step.py tests/test_cli_fail_on_state.py -q`; expected: all pass.
- [ ] **Step 4: Match window names exactly.** Use `tmux list-windows -t <session> -F '#{window_name}'` with `grep -Fxq`. Keep the command a string that contains `tmux list-windows`: existing tests patch on that text.
- [ ] **Step 5: Add the `ready` loop over `ReadyScheduler`.** Policy: `prune` with `--dot-dependency-safe-continue`, else `stop` with `--dot-stop-on-failure`, else `legacy`. Nodes skipped by the start options go in `skipped`. Window names keep the `<label>_<phase>_<index>` form. The "Skipped phases" summary applies to `waves` only.
- [ ] **Step 6: Run and confirm pass.** `pytest tests/test_cli_dot_schedule.py tests/test_cli_dot_wave_step.py tests/test_cli_fail_on_state.py -q`.
- [ ] **Step 7: Document** the option, the three failure policies and the difference in stop semantics in `cli-reference.md`.
- [ ] **Step 8: Commit** `feat(cli): start DOT nodes when their dependencies finish`

---

### Task 3: Epic waves uses `ready` and prunes on failure

**Files:**
- Modify: `examples/workflows/bmad-epic-waves.yaml:117` (docs), `:1722-1800` (`run_waves`)
- Test: `python/tests/test_bmad_epic_waves_safety_nets.py:56-91`

- [ ] **Step 1: Change the policy test and add the schedule test**

`test_run_waves_forwards_only_the_opt_in_continue_policy` becomes `test_run_waves_failure_policy`, parametrized `[(None, True), (False, True), (True, False)]`.

`test_run_waves_schedule_follows_merge_mode`: with `integrate_in_flight` `None` or `True`, the command contains `--dot-schedule ready`. With `False` it contains `--dot-schedule waves`, and stdout names `integrate_in_flight=false` as the reason.

- [ ] **Step 2: Run and confirm failure.** `pytest tests/test_bmad_epic_waves_safety_nets.py -q -k "failure_policy or schedule_follows"`.
- [ ] **Step 3: Implement in `run_waves`.** `stop_on_wave_failure` defaults to `false`; `None` counts as absent. Update the header comment.
- [ ] **Step 4: Run and confirm pass.** `pytest tests/test_bmad_epic_waves_safety_nets.py tests/test_bmad_epic_waves_workflow.py -q`.
- [ ] **Step 5: Commit** `feat(epic-waves): schedule stories by dependency and prune only descendants`

---

### Task 4: Review at the end by default

**Files:**
- Create: `python/src/the_edge_agent/bmad_epic_waves_policy.py`
- Modify: `examples/workflows/bmad-epic-waves.yaml:39-53`, `:1422-1427`
- Test: `python/tests/test_bmad_epic_waves_policy.py`

**Interfaces:**
- Produces: `resolve_review_policy(state: Mapping[str, Any]) -> ReviewPolicy`, frozen dataclass with `review_mode: str`, `defer_tests: bool`, `reason: str`, `ignored_fields: tuple[str, ...]`. A key with value `None` counts as absent. An invalid mode raises `ValueError` containing `review_mode`.

- [ ] **Step 1: Write the failing test**

```python
@pytest.mark.parametrize(("state", "mode", "defer", "ignored"), [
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
])
def test_review_policy(state, mode, defer, ignored):
    p = resolve_review_policy(state)
    assert (p.review_mode, p.defer_tests, p.ignored_fields) == (mode, defer, ignored)
    assert p.reason
```

- [ ] **Step 2: Run and confirm failure.** `pytest tests/test_bmad_epic_waves_policy.py -q`.
- [ ] **Step 3: Implement it and call it from `build_waves`.** Print the mode, the reason and any ignored fields.
- [ ] **Step 4: Run every build_waves test.** `pytest tests/test_bmad_epic_waves_*.py tests/test_bmad_harness.py -q`. If a test covers per-story behaviour and gave no mode, add `review_mode="per_story"` to its state. Do not weaken an assertion.
- [ ] **Step 5: Commit** `feat(epic-waves): review at the end of the epic by default`

---

### Task 5: Integration pass

**Files:**
- Modify: `python/src/the_edge_agent/bmad_epic_waves_batch_review.py`
- Modify: `examples/workflows/bmad-epic-waves.yaml` (header, `state_schema`, `build_waves` preview, `batch_review`)
- Test: `python/tests/test_bmad_epic_waves_integration_pass.py`

**Interfaces:**
- Produces:
  - `INTEGRATION_BATCH_ID = "INTEGRATION"`
  - `BatchReviewConfig.integration_pass: bool = False` (the YAML and the CLI turn it on), `.integration_force: bool = False`, `.integration_story_keys: list[str] = []` (empty means `story_keys`)
  - `build_integration_review_prompt(batch: ReviewBatch, *, repo_path: str, base_sha: str, head_sha: str, communication_language: str = "Português", round_num: int = 1, prior_findings: Sequence[ReviewFinding] = (), suite_status_note: str = "", extra_rules: str = "") -> str`
  - `parse_integration_report(markdown: str, batch: ReviewBatch, *, provider: str = "", model: str = "", round_num: int = 1) -> ParsedBatchReport`
  - `combine_verdicts(batch: Mapping[str, StoryVerdict], integration: Mapping[str, StoryVerdict]) -> dict[str, StoryVerdict]`
  - summary keys `integration: {"ran": bool, "ok": bool, "reason": str}` and `integration_findings: list[dict]`

Decisions:
- The pass runs in round 1 when there is more than one batch, or when `integration_force` is set. If it ran in round 1, it runs in every later round, because each later round follows a fix commit.
- It uses the same report format as a batch, plus a line `- **Stories envolvidas:** <id>, <id>` in each finding. `parse_integration_report` sets `CHANGES_REQUESTED` on each story named in the heading or that line, for `CRITICAL`, `HIGH` and `MEDIUM`. A finding that names no known story makes the report invalid, so the next provider is tried.
- `combine_verdicts` keeps the more severe one: `BLOCKED`, `CHANGES_REQUESTED`, `ERROR`, `MISSING`, `APPROVED`. Its keys are the batch keys.
- Integration verdicts and findings are replaced as a whole each round and never merged into the batch verdicts. `run_review_round` therefore returns them separately.
- Integration findings go to the fix agent with the batch findings.
- The pass failed in its last run, or `run_base_head` is empty: set `halt_reason` after the round loop, starting with `integration pass`. Nothing is promoted. A failure in round 1 does not stop the fix cycle.
- An open finding that names only stories outside `story_keys` also sets `halt_reason`.

- [ ] **Step 1: Write the failing tests**

Reuse the fake-runner style of `test_bmad_epic_waves_batch_review.py`. The runner branches on `batch_id == "INTEGRATION"`. Use `max_stories_per_batch=1` for more than one batch.

| Test | Assertion |
|---|---|
| `test_single_batch_skips_integration_pass` | no call with the integration id; stories promoted; `integration["ran"]` is false |
| `test_multiple_batches_run_one_integration_pass` | exactly one call; its prompt contains `<base>..<head>` and every story key, and contains no diff hunk (`@@`) |
| `test_medium_finding_reopens_every_story_it_names` | batches approve all; a `MEDIUM` finding names two of three; `changes_requested` is those two; only the third is promoted |
| `test_integration_approval_does_not_lift_a_blocked_story` | batch says `BLOCKED`, pass approves; story in `blocked` |
| `test_failed_integration_pass_promotes_nothing` | every provider fails for the pass; `promoted_done == []`; `halt_reason` starts with `integration pass` |
| `test_missing_base_promotes_nothing` | `run_base_head=""`, two batches; same assertions |
| `test_pass_runs_again_after_a_fix` | round 1 finds, fix commits, round 2 approves; two calls; all promoted |
| `test_failure_in_round_one_recovers_after_fix` | pass fails in round 1 while a batch asks for changes; round 2 approves; `halt_reason == ""` |
| `test_finding_without_known_story_uses_fallback_provider` | first provider's report names `999-9`; the fallback is called |
| `test_reviewer_that_edits_the_tree_halts` | the integration runner writes a tracked file; `halt_reason` contains `mutated` |
| `test_report_has_integration_section` | report contains `## Passe de Integração` and the finding title |

- [ ] **Step 2: Run and confirm failure.** `pytest tests/test_bmad_epic_waves_integration_pass.py -q`.
- [ ] **Step 3: Implement the module changes.** The prompt keeps the read-only and credential rules of `build_batch_review_prompt`. It asks only for defects between stories: contracts, schemas, migrations, routes, configuration, duplicated logic.
- [ ] **Step 4: Wire the YAML.** Input `batch_review_integration_pass` (bool, default `true`). The dry-run plan prints `INTEGRATION` when more than one batch is projected.
- [ ] **Step 5: Run and confirm pass.** Add `tests/test_bmad_epic_waves_batch_review.py` to the command; its tests pass unmodified.
- [ ] **Step 6: Commit** `feat(epic-waves): review the whole epic for cross-story defects`

---

### Task 6: Repeatable review

**Files:**
- Modify: `python/src/the_edge_agent/bmad_epic_waves_batch_review.py` (`main`, `build_cli_parser`, report)
- Modify: `examples/workflows/bmad-epic-waves.yaml:1435-1447` (default output directory)
- Test: `python/tests/test_bmad_epic_waves_review_rerun.py`

**Interfaces:**
- Consumes: the Task 5 config fields and summary keys.
- Produces:
  - `RUN_METADATA_NAME = "batch-review-run.json"`, with `{"base_head": str, "story_keys": [str], "integration_open": [finding dict]}`
  - `default_review_output_dir(repo: str | Path, epic_key: str, base_head: str) -> Path` returning `<git common dir>/tea-epic-waves/batch-review/<epic_key>/<base_head[:12]>`
  - `render_rerun_command(config: BatchReviewConfig, output_dir: Path, pending: Sequence[str]) -> str`, shell-quoted with `shlex.join`
  - CLI flag `--no-integration-pass`

The git common dir matches where the merge lock lives. It survives reboots, never shows in `git status`, and `build_waves` does not delete it. Compute the directory after `run_base_head`, which moves above its first use.

- [ ] **Step 1: Write the failing tests**

| Test | Assertion |
|---|---|
| `test_default_output_dir_is_outside_the_worktree_status` | path is under the common dir; writing there leaves `git status --porcelain` empty |
| `test_run_persists_metadata` | the JSON has the full base, all story keys and the open integration findings |
| `test_report_prints_a_parseable_rerun_command` | `build_cli_parser().parse_args` accepts the printed arguments; stories, base and output dir match |
| `test_cli_forces_pass_while_integration_findings_are_open` | metadata has an open finding, one pending story; config has `integration_force` true and `integration_story_keys` equal to the whole run |
| `test_cli_without_base_or_metadata_warns_and_still_promotes` | two batches, no base; the pass is skipped, stderr has a warning, stories are promoted |
| `test_corrupt_metadata_is_an_error` | invalid JSON: non-zero exit and the path in the message; nothing promoted |
| `test_build_waves_does_not_delete_previous_reports` | a file from another run survives a mutating `build_waves` |

- [ ] **Step 2: Run and confirm failure.** `pytest tests/test_bmad_epic_waves_review_rerun.py -q`.
- [ ] **Step 3: Implement.** Write the metadata with `_write_json_atomic`.
- [ ] **Step 4: Run and confirm pass**, together with the Task 5 and existing batch review tests.
- [ ] **Step 5: Commit** `feat(epic-waves): persist review runs and print the rerun command`

---

### Task 7: General retrospective and epic closure

**Files:**
- Create: `python/src/the_edge_agent/bmad_epic_waves_closure.py`
- Modify: `examples/workflows/bmad-epic-waves.yaml:2487-2664` (`verify_epic`, `decide_retro`, `retro_run`), new node `close_epics`, `summary`, edges
- Test: `python/tests/test_bmad_epic_waves_closure.py`

**Interfaces:**
- Produces:

```python
@dataclass(frozen=True)
class EpicClosure:
    closed: tuple[str, ...]               # epic keys that close now, in input order
    already_closed: tuple[str, ...]       # epic and retrospective already done
    pending: dict[str, tuple[str, ...]]   # epic key -> stories that keep it open

def compute_epic_closure(development_status: Mapping[str, Any], epic_nums: Sequence[str],
                         *, unintegrated: Collection[str], suite_green: bool) -> EpicClosure

def flip_epics_done(repo: str | Path, sprint_status_rel: str, epic_keys: Sequence[str],
                    retro_path: str) -> tuple[list[str], str]   # (flipped, error)
```

- State keys: `closed_epics: list`, `open_epics: dict`, `epics_flipped: list`.

Decisions:
- With a red suite nothing closes. `pending` still lists only stories. An epic with no story in the file does not close.
- With one epic, `decide_retro`, the prompt and the flip stay as they are today.
- With several epics, `decide_retro` needs at least one closed epic plus the current `run_retrospective`, `only_wave` and `dry_run` conditions. The agent writes and commits **only** the document and prints `RETRO_DONE: <path>`. `close_epics` checks that the file exists in the repo and is committed, then flips. No document means no flip and a printed reason.
- `flip_epics_done` uses `mark_stories_done` for existing keys, inserts a missing `epic-N-retrospective` after its epic key, writes `# <retro_path>` on the retrospective line, validates the YAML and commits only that file. On any error it restores the file. `flip_epic_status=false` skips it.

- [ ] **Step 1: Write the failing tests**

```python
STATUS = {
    "epic-1": "in-progress", "1-1-a": "done", "1-2-b": "done",
    "epic-11": "in-progress", "11-1-c": "done", "11-2-d": "review",
}

def test_closes_only_complete_epics_and_never_mixes_prefixes():
    c = compute_epic_closure(STATUS, ["1", "11"], unintegrated=(), suite_green=True)
    assert c.closed == ("epic-1",)
    assert c.pending == {"epic-11": ("11-2-d",)}
```

| Test | Assertion |
|---|---|
| `test_red_suite_closes_nothing` | `closed == ()` |
| `test_unintegrated_done_story_keeps_epic_open` | `unintegrated={"1-2-b"}`: `epic-1` is pending on it |
| `test_already_closed_epic_is_untouched` | epic and retrospective `done`: in `already_closed`, not in `closed` |
| `test_epic_without_stories_does_not_close` | not in `closed` |
| `test_flip_preserves_comments_and_adds_missing_retro_key` | comments remain; both keys `done`; one commit touching one file |
| `test_flip_restores_file_on_commit_failure` | a failing pre-commit hook: error returned, file unchanged |
| `test_decide_retro_matrix` (nodes via `run_node`) | multi with one closed: true; multi with none: false; `only_wave` set: false; single epic: same result as `all_done` |
| `test_close_epics_without_document_flips_nothing` | output lacks `RETRO_DONE:`; statuses unchanged; reason printed |
| `test_multi_epic_prompt_lists_closed_and_open` (Jinja render) | contains both epic keys, the pending story and no flip instruction |
| `test_single_epic_prompt_is_unchanged` | render equals a snapshot captured before the change |

- [ ] **Step 2: Run and confirm failure.** `pytest tests/test_bmad_epic_waves_closure.py -q`. Capture the single-epic prompt snapshot from the unmodified YAML now.
- [ ] **Step 3: Implement the module, then the nodes and edges.** `verify_epic` counts all stories of each epic in the file, not only this run's candidates. `summary` prints closed and open epics.
- [ ] **Step 4: Run and confirm pass.** `pytest tests/test_bmad_epic_waves_*.py -q`.
- [ ] **Step 5: Commit** `feat(epic-waves): one retrospective per run closes every complete epic`

---

### Task 8: One skill, docs, and PR 1

**Files:**
- Modify: `examples/skills/bmad-epic-waves/SKILL.md`, `docs/guides/bmad-epic-waves-batch-review.md`, `docs/llm-prompts/DOT_WORKFLOW_ORCHESTRATION_LLM_GUIDE.md`, `examples/workflows/bmad-epic-waves.yaml` (header)
- Create: `docs/guides/bmad-epic-waves-js-migration.md`
- Test: `python/tests/test_bmad_epic_waves_skill.py`

- [ ] **Step 1: Write the failing test**

`test_skill_is_the_only_tracked_copy`: `git ls-files` has exactly one path that ends in `bmad-epic-waves/SKILL.md`.
`test_skill_serves_every_harness`: frontmatter keys are only `name` and `description`; the body names `claude`, `codex`, `agy` and `pi`, and contains `ln -s`.
`test_approved_run_example_uses_the_default_review_policy`: every JSON in a `--input '...'` example parses; the one after "For an approved mutating run" has no `max_review_cycles` and no `review_mode`.
`test_migration_table_covers_every_js_argument`: the guide names each of `repoPath epic epics deps devModel reviewModel maxReviewCycles autoAccept autoModel modelTiers storyOverrides testDesign testDesignFloors skillsDir autoCreateStories stopAfterPrep dryRun onlyWave onlyStories maxParallelStories stopOnWaveFailure reprocessDone runRetrospective flipEpicStatus targetBranch`.

- [ ] **Step 2: Run and confirm failure.** `pytest tests/test_bmad_epic_waves_skill.py -q`.
- [ ] **Step 3: Update the skill.** State that the calling harness does not choose the executing harness. Extend the active-process check to the four harnesses. Replace the `stop_on_wave_failure` advice. Describe the new defaults, the rerun command and the install by symlink.
- [ ] **Step 4: Write the migration guide.** Columns: JS argument, YAML input, difference. `autoAccept`, `storyOverrides` and `targetBranch` are marked removed, each with its nearest alternative. Read the argument meanings in `~/.claude/workflows/README.md`. Note that `stopOnWaveFailure` aborted one epic, while the YAML blocks descendants.
- [ ] **Step 5: Update the two guides and the YAML header**, including the known limit: a new run develops a story in `review` again.
- [ ] **Step 6: Run and confirm pass**, then the whole Python suite, split into parallel shards that share no tmux session. Compare any failure with `main`.
- [ ] **Step 7: Smoke test.** From the worktree, run the YAML with `dry_run: true` on a throwaway BMad repo with two epics, using explicit `deps` so no model is called. Expected: the wave plan, `batch_end` with its reason, and `INTEGRATION` in the projected review.
- [ ] **Step 8: Commit** `docs(epic-waves): one skill for every harness and a JS migration guide`
- [ ] **Step 9: Whole-branch review, then push and open PR 1** against `main`. The body lists the changed defaults first.

---

### Task 9: PR 2, local install and the real run

**Files:**
- Repo `~/.claude/workflows` (`fabceolin/bmad-epic-waves`): delete `bmad-epic-waves.js`, `tier-logic.test.js`, `tests/`; rewrite `README.md`

This task starts after PR 1 is merged by the user and the live checkout is on the updated `main`.

- [ ] **Step 1: Prepare PR 2 in a separate worktree**, so the live tool does not change yet. The README names the replacement, the skill path, the migration guide and the last commit that has the JS. Push and open the PR as a **draft**.
- [ ] **Step 2: Test Codex discovery.** Create `~/.agents/skills/bmad-epic-waves` as a symlink to the repo skill. Move `~/.codex/skills/bmad-epic-waves` to `~/.codex/skills-backup/bmad-epic-waves-20261230`. Ask `codex` to list its skills. If the skill is absent, make `~/.codex/skills/bmad-epic-waves` a symlink instead.
- [ ] **Step 3: Test `pi` discovery** the same way.
- [ ] **Step 4: Switch Claude Code.** Create the `~/.claude/skills/bmad-epic-waves` symlink and check out the PR 2 branch in `~/.claude/workflows`. In a new session, confirm that one `bmad-epic-waves` exists and that it calls `tea run`.
- [ ] **Step 5: Check for copies.** `readlink -f` on each harness path gives the same directory.
- [ ] **Step 6: Real run.** The user picks the epic. Dry-run first, then the approved run from Claude Code. Record in PR 2: start order against dependencies, merges, integration pass result, retrospective.
- [ ] **Step 7: Mark PR 2 ready.** The user merges it. Rollback before the merge: check out `main` in `~/.claude/workflows` and remove the Claude symlink.
