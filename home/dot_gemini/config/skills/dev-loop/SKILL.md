---
name: dev-loop
description: Run an in-session commit-per-round implementation and read-only subagent code-review loop (impl -> code-review -> up to 2 fix/follow-up-code-review rounds) without a separate orchestrator. Only activate when explicitly invoked via /dev-loop.
---

Act as **Coder** in this session and delegate read-only code reviews to one persistent `strict-reviewer` subagent (`Model: "Gemini Neon (High)"` unless overridden). Follow `AGENTS.md` if present; invoking `/dev-loop` grants permission to stage and commit your changed files each round.

## Rules

- **Cap:** 1 initial code review + **at most 2** fix/follow-up-code-review rounds. Never start a 3rd fix or follow-up review.
- **Triage:** Auto-fix **Blocker** and **Warning** only (skip Nits unless requested). If a finding is invalid or conflicts with the contract, stop and report the dispute.
- **Reuse reviewer:** Launch `strict-reviewer` once with `invoke_subagent`, then reuse its `conversationId` via `send_message`.

## Workflow

1. **Implement & commit:** Read `AGENTS.md` (if present), referenced contracts, and relevant local helpers/configs/hooks. Stay in scope, run cheap/read-only guards before expensive checks or mutating state, handle real external/tool edge cases, and add strict behavioral tests (including negative invariants). Pass verification with zero errors or warnings, then stage only your changed files and commit with a Conventional Commit message (`<sha1>`).
2. **Initial code review:** Launch `strict-reviewer` with the Goal/Contract following `/code-review` criteria to review `git show <sha1>` (read-only; group by Blocker/Warning/Nit with `path:line`, issue, minimal fix, or `LGTM`).
3. **Fix & follow-up code review (max 2 rounds):**
   - Stop immediately if `LGTM` or no Blockers/Warnings.
   - Fix Blockers/Warnings with regression tests (without weakening existing assertions), pass verification, and stage + commit only your changed files with a Conventional Commit message (`<new-sha>`).
   - Message the **same** `strict-reviewer` following `/follow-up-code-review` criteria to review `git diff <prev-sha>..<new-sha>` (noting skipped Nits) for Blocker/Warning only.
   - Stop on `LGTM` or after follow-up review #2.
4. **Report:** Final status (`LGTM` or `Stopped after 2 follow-up reviews`), follow-up reviews used (`0`–`2`), commit SHA(s), and any remaining findings or skipped Nits.
