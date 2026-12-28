---
name: dev-loop
description: Run an in-session commit-per-round implementation and read-only subagent code-review loop (impl -> code-review -> up to 2 fix/follow-up-code-review rounds) without a separate orchestrator. Only activate when explicitly invoked via /dev-loop.
---

Act as **Coder** in this session and delegate read-only code reviews to one persistent `strict-reviewer` subagent (`Model: "Gemini Neon (High)"` unless overridden). Follow `AGENTS.md` if present; invoking `/dev-loop` grants permission to stage and commit your changed files each round.

## Rules

- **Cap:** 1 initial code review + **at most 2** fix/follow-up-code-review rounds. Never start a 3rd fix or follow-up review.
- **Triage & disputes:** Auto-fix **Blocker** and **Warning** only (skip Nits unless requested). If a finding is invalid or conflicts with the contract, stop and surface the dispute to the user rather than bouncing it back to the reviewer automatically.
- **Verification bailout (Steps 1 & 3):** Stop patching after two failed fix attempts on the same root cause (or upon hitting an unexpected repo constraint), leave uncommitted edits in place for inspection, and note in the final report that the working tree still has uncommitted edits.
- **Oscillation guard:** Stop if a fix round introduces a recurring Blocker or a conflicting new Blocker in the same area.
- **Reuse reviewer:** Launch `strict-reviewer` once with `invoke_subagent`, then reuse its `conversationId` via `send_message`.

## Workflow

1. **Implement & commit:** Read `AGENTS.md` (if present), referenced contracts, and relevant local helpers/configs/hooks. Stay in scope, run cheap/read-only guards before expensive checks or mutating state, handle real external/tool edge cases, and build strict behavioral tests (including negative invariants). Self-review `git status`, `git diff`, and untracked new files to simplify before verification. Pass verification with zero errors or warnings (or bail out after two failed fix attempts on the same root cause, leaving uncommitted edits in place), then stage only your changed files and commit with a Conventional Commit message (`<sha1>`).
2. **Initial code review:** Launch `strict-reviewer` with the Goal/Contract following `/code-review` criteria to review `git show <sha1>` (read-only; group by Blocker/Warning/Nit with `path:line`, issue, minimal fix, and `(lint-candidate)` where applicable, or `LGTM`).
3. **Fix & follow-up code review (max 2 rounds):**
   - Stop immediately on `LGTM`, no Blockers/Warnings, a dispute, or oscillation (`RECURRING` Blocker or conflicting `NEW` Blocker in the same area).
   - Fix Blockers/Warnings cleanly within scope with regression tests (without weakening existing assertions; do not modify linter or checklist configs for `(lint-candidate)` items—only report them in Step 4). Pass verification (or bail out after two failed fix attempts on the same root cause, leaving uncommitted edits in place), then stage + commit only your changed files with a Conventional Commit message (`<new-sha>`).
   - Message the **same** `strict-reviewer` following `/follow-up-code-review` criteria to review `git diff <prev-sha>..<new-sha>` (noting skipped Nits) for `RECURRING`/`NEW` Blocker/Warning only.
   - Stop on `LGTM`, oscillation, or after follow-up review #2.
4. **Report:** Final status (`LGTM`, `Stopped — blocked (oscillation/dispute/verification)`, or `Stopped after 2 follow-up reviews`), follow-up reviews used (`0`–`2`), commit SHA(s), note that the working tree still has uncommitted edits if bailed out, any remaining findings or skipped Nits, and a `Lint/checklist candidates` section when any `(lint-candidate)` items surfaced.
