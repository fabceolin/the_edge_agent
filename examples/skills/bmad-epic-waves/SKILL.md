---
name: bmad-epic-waves
description: Run the stories of one or more BMad epics in parallel by dependency, each in an isolated git worktree, with a final cross-model review and epic closure. Use when the user asks to run, plan, simulate, resume, or inspect BMad epic waves, to repeat the final review of a run, or to close completed epics.
---

# BMAD Epic Waves

The engine is the TEA workflow `/home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml`.
The user names the target repository, or you infer it from the current workspace.

`claude`, `codex`, `agy`, and `pi` all load this file. The harness that calls the skill does not
choose the harness that runs the stories: `dev_harness` and `review_harness` do. Both default to
`agy`, and both accept `agy`, `claude`, `codex`, or a wrapper of one of them. `pi` can only call the skill.

Read these files for detail, not from memory:

- Operation, final review, run records, closure: `/home/ubuntu/src/the_edge_agent/docs/guides/bmad-epic-waves-batch-review.md`
- Every input and its default: the header of the workflow YAML.
- Arguments of the retired JavaScript workflow: `/home/ubuntu/src/the_edge_agent/docs/guides/bmad-epic-waves-js-migration.md`

## Safety gate

Before any run:

1. Check the engine: `/home/ubuntu/src/the_edge_agent/.venv/bin/tea run --help` must list
   `--dot-schedule`. If it does not, stop and tell the user: the YAML needs a `tea` version newer than 0.10.1.
2. Resolve the absolute repository path. Inspect `git status -sb`, `git worktree list`, and `git stash list`.
3. Check that the repository is on the branch that must receive the merges. The workflow uses the current branch.
4. List the active processes: `pgrep -af 'tea run|bmad_epic_waves|claude|codex|agy|(^|/)pi( |$)'`.
   Find out which of them work on this repository.
5. Do not start a second run on the same repository. Avoid a dry plan during a run too: without `deps`,
   it starts an agent with write permission in the same checkout.
6. For a new or multi-epic request, run a dry plan first. Report the candidate stories, the missing story
   files, the waves, and the blockers. Do not turn a dry plan into an execution without approval.

Preserve the changes of the user. Do not reset, stash, delete worktrees, or resolve conflicts by hand
without explicit authorization. If the repository is dirty, ask for direction before a mutating run.

## Commands

Start all three commands as long-running background processes: the dry plan, the run, and the review command
of the report. Each one blocks until its work ends, and a run can take hours. Write the output to a file
outside the repository:

```bash
nohup setsid env <command> > /absolute/path/run.log 2>&1 < /dev/null &
```

- Keep the parent process alive. It starts the next stories and does the final merge, the review, and the closure.
- Do not kill the parent when a shell call times out. A timeout of your shell is not a failure of the run.
- Check the parent process with `pgrep -af 'bmad-epic-waves.yaml|bmad_epic_waves_batch_review'`.
- The stories in `tmux` can continue without the parent, and that command does not list them. Check them with
  `pgrep -af 'bmad-story-cycle.yaml|bmad_epic_waves_integrate'` and `tmux list-windows -a`.
- The log stays silent while the stories run. Use `tmux` to see their progress.

Dry plan. It runs no story, but one model call infers the graph unless the input has `deps`:

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"epic-30","repo_path":"/absolute/path/to/repo","dry_run":true}'
```

For an approved mutating run, omit `dry_run`:

```bash
TEA_BIN=/home/ubuntu/src/the_edge_agent/.venv/bin/tea TEA_SHELL_VERBOSE=1 \
/home/ubuntu/src/the_edge_agent/.venv/bin/tea run -vvv \
  /home/ubuntu/src/the_edge_agent/examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"epic-30","repo_path":"/absolute/path/to/repo"}'
```

Forms of `arg`:

- `"epic-30"` or `"30"`: one epic.
- `"8,29"`: an explicit list of epics.
- `"all"` or `"pending"`: every story that is not `done`. Use it only when the user asks for all pending work.
  It skips an epic without such a story, so use an explicit list to close that epic.

## Defaults that matter

- A story starts when its dependencies finish and one of the `dot_max_parallel` slots (4) is free.
- `stop_on_wave_failure` is `false`: a failure blocks only the descendants of the failed story.
  With `true`, no new story starts after the first failure. Active stories finish in both cases.
- The review runs once, after all stories (`review_mode: "batch_end"`). The full test suite also waits
  for the end (`defer_tests: true`).
- `max_review_cycles` or `review_handoff` without `review_mode` selects `per_story`: review and full suite
  inside each story. Pass them only when the user wants that mode.
- With more than one review batch, an integration pass looks for defects between stories. When the pass is
  due, no story becomes `done` without a valid pass.
- There is no fallback reviewer by default. `"review_fallback_harness":"claude"` adds one.
- To run a subset, use `story_keys` with full story keys. `only_wave: N` also runs the waves after N.

## During the run

The tmux session has the epic key as its name: `epic-30`, `epics-8-29`, or `epics-all`.

```bash
tmux list-windows -t epic-30
tmux capture-pane -p -t epic-30:<window-name> -S -200
```

Do not kill windows or story processes. Panes can show source code, prompts, and command output: treat them
as sensitive. The workflow owns story creation, merges, status changes, review, and retrospective. Do not
repeat those edits yourself. Report progress, failures, conflicts, and blockers to the user.

## Resume an interrupted run

1. Check that no process of the old run is active, including the stories in `tmux`.
2. If stories are in `review`, repeat the review first. Without a report, use section 4 of the guide.
   A run interrupted before its review has no record. Pass `--base-head <commit before the first merge>`:
   without it, the integration pass does not run, and the stories can still become `done`.
3. Run `git status` in each worktree of a `story/<key>` branch, and show uncommitted files to the user.
   A new run reuses a clean worktree that has commits, and refuses to start when such a worktree is dirty.
   It also keeps a worktree without new commits that has uncommitted files, or that git cannot read.
   Then only that story and its descendants stop. To continue, commit the files there, or remove the
   worktree by hand after the user agrees. Ignored files are not protected.
4. Start the run again with the same `arg`. Another `arg` uses another directory, and the run refuses the old worktrees.

## After the run

1. Read the final summary, `git status -sb`, the sprint status, and the remaining worktrees.
   **Exit code 0 does not mean that the epic is complete.** Read `final_status`: only `completed` does.
   For an exit code of 1 after an incomplete run, add `--fail-on-state 'final_status=incomplete'` to `tea run`.
   A run that stops earlier, for example without the lock, has another `final_status` and still exits with 0.
2. Report the integrated stories, the test result, the closed epics, and everything that stays open.
3. If stories stay in `review`, read the report. Correct the findings and commit the corrections.
4. Then run the command in the section "Repetir o Review" of the report. It reviews only the pending stories.
   If it contains `[REDACTED]`, fill in the real value first. The command refuses that text.
5. After a review that ends without pending stories, run the workflow again to close the epics.
   Use the epic or an explicit list as `arg`. This run also develops every story that is not `done`,
   so make a dry plan first and show it to the user.

Special cases:

- **Provider error, such as a quota:** repeat the review with another harness. Add `--providers claude` to the
  printed command to replace the reviewer, or `--fallback-harness claude` to add a fallback. In a new run,
  use `review_harness` or `review_fallback_harness`.
- **`per_story` with `review_handoff: "manual"`:** there is no batch report. The user gives the verdict of each
  story in `review`. Section 4 of the guide has a review command for these stories.

Rules:

- **Never set a story to `done` by hand to get past a halted or incomplete review.** The halt blocks
  closure only in its own run. The next run can then close the epic with the finding open.
- Repeat the review before a new run. A new run develops a story in `review` again.
- A run without a test command closes no epic. Pass `test_command` when the workflow finds none.
- If a halt names a stale or corrupt `batch-review-run.json`, show it to the user before you delete it.
  Its open findings are lost, and the stories can then become `done` without the integration pass.
  Note the findings, correct them, and commit before you repeat the review.
- A red suite, a conflict, or a failed story is a blocker to report. Never use `git reset --hard`,
  `git checkout --`, or recursive deletion as cleanup.

## Install

Every harness uses this one directory through a symlink. Do not copy it: a copy becomes outdated.
If a target already exists, stop and look at it first.

```bash
SKILL=/home/ubuntu/src/the_edge_agent/examples/skills/bmad-epic-waves
ln -sn "$SKILL" ~/.agents/skills/bmad-epic-waves                   # codex and pi
ln -sn "$SKILL" ~/.claude/skills/bmad-epic-waves                   # claude
ln -sn "$SKILL" ~/.gemini/antigravity-cli/skills/bmad-epic-waves   # agy
```

The documentation of `pi` 1.10.0 lists `~/.agents/skills`. Discovery by `codex` in that directory is not
tested yet. If `codex` does not list the skill, link it at `~/.codex/skills/bmad-epic-waves` instead.
Keep only one of the two for `codex`.

Communicate in the language of the user.
