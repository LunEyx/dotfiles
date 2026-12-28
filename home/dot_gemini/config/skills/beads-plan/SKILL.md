---
name: beads-plan
description: Turn a spec or idea into an audited Beads Epic and coder-ready Tasks with dependencies. Only activate when explicitly invoked via /beads-plan.
---

Turn an agreed spec (e.g. from `/grill-me`) or feature idea into a Beads Epic and dependency-ordered Tasks ready for automated execution. Do not edit repository code or create Beads issues until the user approves the plan.

## Workflow

1. **Ground & clarify:** Read relevant codebase files, configs, and hooks. If any load-bearing architectural, scope, or failure-mode ambiguities remain, resolve them with concise multiple-choice questions (with tradeoffs and a recommendation) before decomposing; otherwise skip straight to Step 2.
2. **Decompose into a task DAG:**
   - Plan one `epic` (add `story` containers only for large epics) and right-sized, single-PR child tasks (`feature`, `bug`, `task`, `chore`), each covering one cohesive module or vertical slice plus its tests.
   - Keep parallel siblings file-disjoint to avoid merge conflicts: extract shared schema/helper and shared-config/hook/worktree prerequisites first, or serialize overlapping file edits with blocking dependencies.
   - Specify **behavior, public contracts, and invariants** for every task—do not prescribe internal variable names, private helpers, or literal control-flow order unless flagging a non-obvious trap:
     - **Description:** Goal and explicit Non-Goals.
     - **Design:** Public files/exports, ordering and negative invariants (what must *not* happen), and real external/tool/repo-hook edge cases.
     - **Acceptance:** Concrete behavioral test scenarios (positive, negative, and boundary/error paths) plus any task-specific verification checks beyond the repo's default verification gates.
3. **Pre-audit:** Launch a read-only `strict-reviewer` subagent in `/spec-review` mode to audit the proposed Epic, contracts, and DAG. Resolve all Blocker and Warning findings before presenting.
4. **Approval gate:** Present a concise summary table (Epic, waves/order, types, dependencies, touched files, key contract highlights) and wait for explicit user approval.
5. **Create in Beads:** After approval, create the Epic, child tasks, and dependencies in `bd`, verify no cycles with `bd dep cycles`, and report the created IDs and initial `bd ready` wave.
