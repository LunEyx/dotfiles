---
name: dev-loop
description: Run an in-session commit-per-round implementation and read-only subagent code-review loop (impl -> code-review -> up to 2 fix/follow-up rounds). Only activate when explicitly invoked via /dev-loop.
---

Act as **Coder** in this session and delegate read-only reviews to the `strict-reviewer` subagent. Invoking `/dev-loop` grants permission to stage and commit your changed files each round.

## Rules

- **Cap:** 1 initial review + **at most 2** fix/follow-up rounds. Never start a 3rd.
- **Triage & disputes:** Auto-fix **Blocker** and **Warning** only (skip Nits unless requested). If a finding is invalid or conflicts with the contract, stop and surface the dispute to the user.
- **Verification bailout:** Follow `/impl` and `/fix-review` bailout rules; if blocked, leave uncommitted edits in place and note it in the final report.
- **Oscillation guard:** Stop if a fix round produces a `RECURRING` Blocker or a conflicting `NEW` Blocker in the same area.

## Workflow

1. **Implement & commit (`<sha1>`):** Execute `/impl`.
2. **Initial review:** Launch a `strict-reviewer` subagent using `/code-review` on `<sha1>` with the task Goal/Contract (keep its conversation ID for follow-up rounds).
3. **Fix & follow-up (max 2 rounds):**
   - Stop immediately on `LGTM`, no Blockers/Warnings, a dispute, or oscillation.
   - Execute `/fix-review` for accepted Blockers/Warnings and commit (`<new-sha>`).
   - Reuse the same `strict-reviewer` session via `send_message` using `/follow-up-code-review` on `git diff <prev-sha>..<new-sha>` (noting skipped Nits).
   - Stop on `LGTM`, oscillation, or after follow-up review #2.
4. **Report:** Final status (`LGTM`, `Stopped — blocked (oscillation/dispute/verification)`, or `Stopped after 2 follow-up reviews`), follow-up rounds used (`0`–`2`), commit SHA(s), uncommitted-edits note if bailed out, and any remaining findings or skipped Nits.
