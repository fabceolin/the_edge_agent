---
name: bmad-epic-waves
description: Execute the BMad Epic Waves workflow from the_edge_agent for one epic or the pending epics in a repository. Use when the user asks to run, resume, simulate, or inspect BMAD epic waves, parallelize stories by dependency, create missing story files, integrate isolated worktrees, or close completed epics.
---

# BMAD Epic Waves

Use the TEA workflow at `/home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml` to execute BMAD stories in dependency waves. The target repository is supplied by the user or inferred from the current workspace.

## Safety gate

Before any mutating run:

1. Resolve the absolute target repository path and inspect `git status -sb`, `git worktree list`, and active `tea run`/`agy`/`claude` processes.
2. Check for an active `.claude/.bmad-epic-waves.lock` or another workflow using the same repository. Do not start a second mutating run while one is active.
3. Run a dry plan first for a new or multi-epic request. Report the candidate stories, missing story files, dependency waves, and explicit blockers.
4. Preserve unrelated user changes. Do not reset, stash, delete worktrees, or resolve conflicts manually unless the workflow or the user explicitly authorizes that exact action.

If the repository is dirty, distinguish pre-existing changes from workflow changes and stop for direction when the workflow's merge/commit safety cannot be established.

## Commands

Run from any directory with the absolute workflow and repository paths. Always set
`TEA_BIN` explicitly because the example workflow may otherwise resolve a developer-specific
fallback path. Run in debug/streaming mode by default for mutating waves:

- `TEA_SHELL_VERBOSE=1` streams shell-provider LLM output into the story's tmux window in real time.
- `-vvv` enables TEA DEBUG logging for the orchestrator.
- The environment is inherited by the nested `tea` processes started in tmux, so each story window
  shows the agent's live output instead of remaining blank until completion.

Dry plan:

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea \
TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"pending","repo_path":"/home/ubuntu/src/licityeasy","dry_run":true}'
```

Use these `arg` forms:

- `"epic-30"` or `"30"`: one epic.
- `"pending"`: all non-`done` stories discovered in the repository; use only when the user explicitly requests all pending work.
- `"all"`: all stories, including stories from every discovered epic that are not `done`.
- `"8,29"` or `"epic-8,epic-29"`: a selected multi-epic run.

For an approved mutating run, omit `dry_run` or set it to `false`:

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea \
TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"epic-30","repo_path":"/home/ubuntu/src/licityeasy","max_review_cycles":3,"run_retrospective":true,"flip_epic_status":true}'
```

Monitor the tmux session while the parent command remains active. The session name is normally the
epic key (`epic-30`) or `epics-all` for a multi-epic run:

```bash
tmux list-windows -t epic-30
tmux attach -t epic-30
tmux capture-pane -p -t epic-30:<window-name> -S -200
```

Detaching with `Ctrl-b d` leaves the wave running. Do not kill a window to leave the viewer. DEBUG
output can contain source excerpts, prompts, model responses, and command output; treat the tmux
session and captured panes as potentially sensitive.

Useful controls:

- `only_wave`: run one numbered wave after inspecting the plan.
- `stop_after_prep`: create missing story files and stop before implementation.
- `auto_create_stories`: disable only when every candidate story file already exists.
- `auto_model`: defaults to `true`; classifies complexity plus risk and applies the balanced routing policy below. Set `false` for the conservative single-model path.
- `dev_harness`: CLI/harness for story creation, development, fixes, finish and LLM orchestration; accepts a canonical family (`agy` default, `claude`, `codex`), any prefix-matching wrapper/path (e.g. `claude-b`, `/home/ubuntu/.local/bin/claude-b`, `codex-work`), or explicit `<family>:<binary>` syntax (e.g. `claude:/opt/bin/my-wrapper`). Optional `dev_harness_command` overrides the executable directly.
- `dev_model`: model used by story creation, graph/orchestration and the conservative fallback; defaults to `gemini-4-neon-xhigh` (`agy`), `claude-opus-5` (`claude`), or `gpt-5.6-sol` (`codex`). Classified story routes use their explicit policy models.
- `review_harness`: CLI/harness for adversarial review; same harness-agnostic syntax as `dev_harness` (`agy` default, `claude`, `codex`, `claude-b`, `<family>:<binary>`). Optional `review_harness_command` overrides the executable directly.
- `review_model`: model used for adversarial review; defaults to `claude-opus-5-5-high` (`agy` — cross-model using the separate Claude/GPT quota pool), `claude-opus-5` (`claude`), or `gpt-5.6-sol` (`codex`).
- `model_tiers`: optional mapping from an effective route to a named shell provider in `bmad-story-cycle.yaml`.
- `fix_model_tiers`: optional mapping from an effective route to the provider used by the first promoted fix.
- `dot_max_parallel`: maximum number of stories concurrently executed within each dependency wave; default is `4`.
- `max_review_cycles`: automatic review cycles per story; default is 3. `0` turns the automatic review off (dev goes straight to finish); `1` runs a single review plus one final, un-reviewed fix. Use these when you intend to review the stories yourself afterwards.
- `review_mode`: `"per_story"` (default — classic review inside each story worktree) or `"batch_end"` (waves run without per-story review, forcing `max_review_cycles=0` and `review_handoff="manual"`, and once all waves integrate, runs a parallel read-only cross-model batch review across all integrated stories, optionally fixing + testing + re-verifying findings, then promoting `APPROVED` stories from `review` to `done` before `verify_epic`).
- `defer_tests`: defaults to `false`. When `true`, skips the full repository `test_command` inside each story worktree (stories run only targeted tests + lint) and runs the full suite once at the end after all waves integrate (inside `batch_review` and/or `verify_epic`). Pairs cleanly with `review_mode: "batch_end"`.
- `batch_review_max_stories`: max stories per parallel review batch (default `4`; grouped by epic in balanced chunks).
- `batch_review_max_parallel`: concurrent review batches per provider pool (default `4`).
- `batch_review_max_rounds`: max rounds in `batch_end` mode (default `2`: Round 1 full review -> consolidated fix + test suite -> Round 2 focused cross-model re-verification over the fix diff and any overlapping approved stories; set `1` for review + report only).
- `batch_review_auto_fix`: whether `batch_end` automatically runs the consolidated fix-test-commit-reverify loop for `CHANGES_REQUESTED` stories (defaults to `true` when `batch_review_max_rounds >= 2`, `false` when `<= 1`).
- `batch_review_providers`: optional list of cross-model reviewer pools for parallel round-robin execution with automatic cross-provider fallback, e.g. `["claude", "codex"]` or `[{"harness":"claude","model":"claude-opus-5","workers":4},{"harness":"codex","model":"gpt-5.6-sol","workers":4}]`. When omitted, uses `review_harness` + `review_model`.
- `review_fallback_harness` / `review_fallback_model`: optional fallback-only reviewer used automatically if the primary `review_harness` fails (429/quota exhaustion, timeout, or incomplete verdict table).
- `batch_review_fix_harness` / `batch_review_fix_model`: harness and model for the consolidated fix agent (defaults to `dev_harness` / `dev_model`).
- `batch_review_output_dir`: directory for per-round prompts, batch reports, resumable `progress.json`, and `batch-review-report.md` (defaults to `<receipts_dir>/batch-review`; pass a persistent path if you want cached batch resumes across restarted runs).
- `batch_review_extra_rules`: optional repo-specific safety/review rules appended to batch reviewer and fix prompts.
- `review_handoff`: what happens to a story that ends without an `APPROVED` verdict. Defaults to `manual` when `max_review_cycles <= 1` and to `block` otherwise.
  - `block` is the historical fail-closed path: no commit, no merge, the worktree stays intact for you to finish by hand.
  - `manual` commits the story and merges it through the normal queue, but records `final_status=manual_review`: sprint-status gets `review` instead of `done`, the final report lists the pending stories, and the epic neither closes nor triggers the retrospective until you review them and flip the status to `done` yourself.
  - A `BLOCKED` verdict (reviewer declaring a critical blocker) stays fail-closed in both modes.
- `run_retrospective`: write the retrospective after a complete single-epic run; default is true.
- `flip_epic_status`: allow the workflow to mark the epic and retrospective done; default is true.
- `stop_on_wave_failure`: keep true unless the user explicitly asks to continue after a failed wave.
- `reprocess_done`: normally false; enable only for intentional reprocessing.
- `story_keys`: restrict a controlled pilot to named stories when supported by the workflow.

Default balanced routing (`dev_harness:"agy"`, `review_harness:"agy"`) preserves a stronger cross-model reviewer:

| Effective route | Development (`agy`) | First normal fix (`agy`) |
|---|---|---|
| `trivial` | `gemini-4-hydrogen-low` | `gemini-4-hydrogen-medium` |
| `small` | `gemini-4-hydrogen-medium` | `gemini-4-carbon-medium` |
| `standard` | `gemini-4-carbon-medium` | `gemini-4-neon-high` |
| `transversal` | `gemini-4-carbon-high` | `gemini-4-neon-xhigh` |
| `high_risk` | `gemini-4-neon-high` | `gemini-4-neon-xhigh` |
| `frontier` | `gemini-4-neon-xhigh` | `gemini-4-neon-xhigh` |

The reviewer defaults to `claude-opus-5-5-high` via `agy` (separate Claude/GPT quota pool and cross-model review). Pass `"review_harness":"claude"` to run the reviewer in Claude Code CLI directly, or `"dev_harness":"claude"` to run development in Claude Code CLI (`sonnet` low/medium + `opus` medium/high/xhigh; `claude_fable` and `claude_max` remain opt-in via `model_tiers`). A structural finding or a second `CHANGES_REQUESTED` forces the fix to `frontier` (`gemini-4-neon-xhigh` on `agy`, `claude-opus-5/xhigh` on `claude`). Non-approved stories skip the finish LLM; approved stories use `agy_finish` (`gemini-4-hydrogen-low`) to execute the existing test/commit/status protocol. Missing classifications, explicit `deps`, malformed risk flags, and `auto_model:false` fail safe to the conservative `dev_model` route (`gemini-4-neon-xhigh` on `agy`).

Common harness presets (see [docs/guides/bmad-epic-waves-batch-review.md](../../docs/guides/bmad-epic-waves-batch-review.md) for the full operational guide):

1. **Recommended default** — AGY Gemini 4 balanced waves without per-story review or per-story full test suite (`review_mode: "batch_end"`, `defer_tests: true`) + final parallel read-only cross-model batch review on AGY (`claude-opus-5-5-high`) with automatic fallback to Claude Code (`claude-opus-5`):

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea \
TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"epic-30","repo_path":"/home/ubuntu/src/licityeasy","review_mode":"batch_end","defer_tests":true,"dev_harness":"agy","review_harness":"agy","review_fallback_harness":"claude","batch_review_max_stories":4,"batch_review_max_parallel":4,"batch_review_max_rounds":2}'
```

2. Dual-pool cross-model batch review at the end (Claude Opus 5 + Codex GPT-5.6 Sol in parallel with cross-fallback):

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea \
TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"epic-30","repo_path":"/home/ubuntu/src/licityeasy","review_mode":"batch_end","defer_tests":true,"dev_harness":"agy","batch_review_providers":["claude","codex"],"batch_review_max_stories":4,"batch_review_max_rounds":2}'
```

3. Classic per-story review — AGY Gemini 4 balanced dev + AGY Claude Opus 5.5 review inside each worktree:

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea \
TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"epic-30","repo_path":"/home/ubuntu/src/licityeasy"}'
```

4. AGY dev + Claude Code CLI per-story review:

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea \
TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"epic-30","repo_path":"/home/ubuntu/src/licityeasy","dev_harness":"agy","review_harness":"claude"}'
```

5. Everything in Claude Code CLI (per-story review):

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea \
TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"epic-30","repo_path":"/home/ubuntu/src/licityeasy","dev_harness":"claude","review_harness":"claude"}'
```

6. Force single-model conservative AGY behavior (`gemini-4-neon-xhigh`):

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea \
TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"all","repo_path":"/home/ubuntu/src/licityeasy","auto_model":false,"dev_harness":"agy","dev_model":"gemini-4-neon-xhigh","review_harness":"agy","review_model":"claude-opus-5-5-high","dot_max_parallel":4}'
```

Standalone batch review CLI (to run or resume the exact same batch reviewer over already-merged stories currently in `review` in `sprint-status.yaml`):

```bash
/home/ubuntu/src/the_edge_agent/.venv/bin/python -m the_edge_agent.bmad_epic_waves_batch_review \
  --repo /home/ubuntu/src/licityeasy \
  --stories from-sprint-status \
  --review-harness agy --review-model claude-opus-5-5-high \
  --fallback-harness claude --fallback-model claude-opus-5 \
  --fix-harness agy \
  --max-stories 4 --max-parallel 4 --max-rounds 2 \
  --defer-tests --test-command "make test"
```

Inspect the dry-plan model lines before execution: they include base tier, risk flags, effective
route, concrete model/effort label, development provider, and promoted fix provider.

## Execution protocol

1. Discover status from `_bmad-output/implementation-artifacts/sprint-status.yaml`; treat `done` as complete and preserve explicit gates, research-only stories, and stories blocked by prerequisites.
2. Use `dry_run:true` for `pending`, `all`, or a list of epics. Do not silently turn a dry plan into execution.
3. Check the generated dependency graph. The workflow creates isolated git worktrees, executes each wave, serializes merges, verifies ancestry and tests, then marks only proven integrations as `done`.
4. Let the workflow handle story creation, review cycles, merges, conflict gates, status commits, verification, and single-epic retrospectives. Do not duplicate those edits in the parent agent.
5. Monitor long runs through the debug-enabled tmux windows and communicate wave boundaries, failures, conflicts, and blockers. Prefer `tmux capture-pane` for non-interactive checks; use `tmux attach` when a human wants to watch directly. If a story fails while `stop_on_wave_failure:true`, stop scheduling new stories for that wave but let every story already running finish its current cycle and report its result before closing the wave. Never terminate the wave's tmux/session or kill in-flight story processes merely because the wave has failed.
6. If the workflow stops, inspect its final report and repository status before resuming. A wave is considered finished only after all already-started stories have reached a terminal result or their configured timeout.
7. After completion, verify `git status -sb`, the sprint status, the final test result, and any remaining worktrees. Report exact stories/waves completed and anything not integrated.

## Failure handling

- A failed or conflicted story remains incomplete; do not mark it `done` manually.
- With `stop_on_wave_failure:true`, failure stops only the dispatch of new stories; it does not cancel stories already executing. Wait for the active stories in that wave to complete or reach their configured timeout, preserve their worktrees and evidence, and only then finalize the failed wave.
- A red suite, missing story, invalid sprint status, unresolved conflict, or failed ancestry gate is fail-closed. Report the blocker and preserve the evidence.
- Never use `git reset --hard`, `git checkout --`, `git merge --abort`, or recursive deletion as a generic cleanup step. Only the workflow's own guarded rollback may perform its documented rollback, and only after confirming its target.
- Do not run `pending` against a repository with another active epic-wave session, uncommitted operator work, or unexplained locked worktrees.

## Communication

Communicate in the user's language. Before execution state the target repo, selected epics, dry-run result, and mutating options. During execution give concise progress updates. Finish with the workflow's final status, stories integrated, test result, retrospective/status changes, and explicit blockers.
