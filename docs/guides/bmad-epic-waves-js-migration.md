# BMAD Epic Waves: Migration from the JavaScript Workflow

The Claude Code workflow `bmad-epic-waves.js` is retired. The TEA workflow `examples/workflows/bmad-epic-waves.yaml` is now the only engine. This guide maps each JavaScript argument to its YAML input.

For operation, the final review, run records, and closure, read [bmad-epic-waves-batch-review.md](./bmad-epic-waves-batch-review.md) (in Portuguese).

> **Requirement:** the YAML needs a `tea` version newer than 0.10.1. An older version rejects the `--dot-schedule` option. To check, run `tea run --help` and look for that option.

## Before and after

JavaScript, from Claude Code only:

```js
Workflow({
  scriptPath: "~/.claude/workflows/bmad-epic-waves.js",
  args: { repoPath: "/absolute/path/to/repo", epics: [12, 36], onlyStories: ["12-3"] }
})
```

TEA, from any harness or from a shell:

```bash
tea run examples/workflows/bmad-epic-waves.yaml \
  --input '{"arg":"12,36","repo_path":"/absolute/path/to/repo","story_keys":["12-3-export-report"]}'
```

`claude`, `codex`, `agy`, and `pi` use the same skill, `examples/skills/bmad-epic-waves/SKILL.md`. Its "Install" section has the symlink commands.

## What changes in practice

- **The default models change.** The YAML runs development and review through `agy`. To stay on Claude Code, pass `"dev_harness":"claude","review_harness":"claude"`.
- **The review runs once, at the end.** The JavaScript workflow reviewed each story before its merge. To keep that behavior, pass `"review_mode":"per_story"`.
- **Unreviewed code reaches the branch first.** With the default, stories merge with the status `review` and become `done` after the final review.
- **A failure blocks only the descendants of the failed story.** Other stories continue, also in the same epic.
- **Several epics get one general retrospective.** The JavaScript workflow wrote one for each epic.
- **There is no `/workflows` view and no cached resume.** Use the tmux session, the review records, and the preserved worktrees.

Both engines start a story when its own dependencies have merged.

## Arguments

| JS argument | YAML input | Difference |
| --- | --- | --- |
| `repoPath` | `repo_path` | None. |
| `epic` | `arg` | Same forms: `"epic-10"`, `"10"`, or `10`. |
| `epics` | `arg` | A string with the list: `"12,36"`. The YAML also accepts `"all"` and `"pending"`, which select every story that is not `done`. |
| `deps` | `deps` | Same shape: `{"10-2": ["10-1"]}`. It also skips the classification and the check for blockers in other epics. |
| `devModel` | `dev_model` | The default depends on `dev_harness`, not on the session. A classified story ignores it: pass `"auto_model": false` to use one model for every story. |
| `reviewModel` | `review_model` | The default is `claude-opus-5-5-high` through `agy`. `null` does not inherit a session model. |
| `maxReviewCycles` | `max_review_cycles` | The default is also 3, but only in `per_story`. Without `review_mode`, this field selects `per_story`. With an explicit `batch_end`, it is ignored with a warning. **The values 1 and 0 are different.** See the section about `maxReviewCycles`. |
| `autoAccept` | **Removed** | Nearest: `max_review_cycles` with `"review_handoff": "manual"`. A story without approval merges with the status `review`, not `done`. A `BLOCKED` story does not merge. |
| `autoModel` | `auto_model` | The default is `true`, not `false`. Risk flags can also raise the model route. After a failure, the YAML can escalate up to `frontier`. |
| `modelTiers` | `model_tiers` | A value is the name of a shell provider in `bmad-story-cycle.yaml`, not a `{model, effort}` object. The YAML has six routes: it adds `transversal` and `high_risk`. |
| `storyOverrides` | **Removed** | Nearest: a separate run with `story_keys`, `"auto_model": false`, and the `dev_model` and `review_model` of that story. |
| `testDesign` | `test_design` | Same values: `auto`, `off`, `force`. When no story has a classification, `auto` asks for no test plan. The JavaScript workflow asked for `targeted`. |
| `testDesignFloors` | `test_design_floors` | None. |
| `skillsDir` | `skills_dir` | The default is the first directory that exists: `.claude/skills`, `.agent/skills`, or `.agents/skills`. |
| `autoCreateStories` | `auto_create_stories` | The YAML declares the field, but no step reads it. Missing stories are always created. Run a dry plan first to see how many are missing. |
| `stopAfterPrep` | `stop_after_prep` | None. |
| `dryRun` | `dry_run` | Without `deps`, one model call infers the graph. The dry plan also shows the batches of the final review. |
| `onlyWave` | `only_wave` | **Different.** The YAML starts at wave N and also runs the later waves. The skipped stories count as finished dependencies. To run a slice, use `story_keys`. |
| `onlyStories` | `story_keys` | The YAML needs the full story key. A prefix such as `"46-5"` selects nothing. |
| `maxParallelStories` | `dot_max_parallel` | The default is 4. The JavaScript default was unlimited for one epic and 8 for several. |
| `stopOnWaveFailure` | `stop_on_wave_failure` | **Different.** The default changes from `true` to `false`. See the next section. |
| `reprocessDone` | `reprocess_done` | None. |
| `runRetrospective` | `run_retrospective` | One document for the whole run, not one for each epic. As before, `false` also skips the change of the epic status. |
| `flipEpicStatus` | `flip_epic_status` | With several epics, code writes the status, and only for complete epics. |
| `targetBranch` | **Removed** | The YAML always merges into the current branch of the repository. Nearest: check out the target branch before the run. |

### `maxReviewCycles` in detail

| Value | JavaScript | YAML |
| --- | --- | --- |
| `1` | One cycle. The gate stays: a story without approval does not merge. | `review_handoff` defaults to `manual`. A story without approval merges with the status `review`, unless it is `BLOCKED`. |
| `0` | Falls back to 3. | The review is off, and `review_handoff` defaults to `manual`. Every story merges with the status `review`. |

To keep the JavaScript gate with one cycle, pass `"max_review_cycles": 1, "review_handoff": "block"`. With this setting, the YAML runs one review and no fix. To also get one fix and a new review, use `2`.

### `stopOnWaveFailure` in detail

| Setting | Scope of a failure |
| --- | --- |
| JavaScript, `true` (default) | Aborts the epic of the failed story. Other epics continue. Dependents of the story are skipped in every epic. |
| JavaScript, `false` | Skips only the dependents of the story. |
| YAML, `false` (default) | Blocks only the descendants of the story, in every epic. |
| YAML, `true` | Starts no new story in **any** epic. Active stories finish. |

The YAML has no setting that aborts one epic only.

## Known limits

- **A new run develops a story in `review` again.** The YAML treats every story that is not `done` as a candidate. To repeat only the review, run the command in the section "Repetir o Review" of the review report.
- **Never set a story to `done` by hand to get past a halted or incomplete review.** The next run can then close the epic with the finding open.
- **A run without a test command closes no epic.** Pass `test_command` when the workflow finds none.
- **`"arg": "all"` skips an epic without a candidate story.** To close an epic whose stories are all `done`, use an explicit list.
