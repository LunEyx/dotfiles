---
name: beads-plan
description: Turn a spec or idea into an audited Beads Epic and coder-ready Tasks with dependencies for automated dev-loop execution. Only activate when explicitly invoked via /beads-plan.
---

Turn an agreed spec (e.g. from `/grill-me`) or feature idea into a Beads Epic and dependency-ordered Tasks ready for automated execution (`/dev-loop` or a runner). Do not edit repository code or create Beads issues until the user approves the plan.

## Workflow

1. **Ground & clarify:** Read `AGENTS.md` (if present) and the relevant codebase files/configs/hooks. If any load-bearing architectural, scope, or failure-mode ambiguities remain, resolve them with concise multiple-choice questions (with tradeoffs and a recommendation) before decomposing or invoking `strict-reviewer`; otherwise skip straight to Step 2.
2. **Decompose into a task DAG:**
   - Plan one `epic` (add `story` containers only for large epics) and right-sized, single-PR child tasks (`feature`, `bug`, `task`, `chore`).
   - Size each task around one cohesive module or vertical slice plus its tests (`~100–400 LOC where practical`).
   - Keep parallel siblings file-disjoint to avoid merge conflicts: extract shared schema/helper and shared-config/hook/worktree prerequisites first, or serialize overlapping file edits with blocking dependencies.
   - Write coder-ready fields for every task (specify **behavior, public contracts, and invariants**—do not prescribe internal variable names, private helpers, or literal control-flow order unless flagging a non-obvious trap):
     - `--description`: **Goal** and explicit **Non-Goals**.
     - `--design`: public files/exports, ordering invariants (cheap/read-only guards before expensive checks or mutations), negative invariants (what must *not* happen, e.g. skipped calls or omitted payloads), and real external/tool edge cases (error streams, no-op cases, repo config/hook constraints).
     - `--acceptance`: concrete behavioral test scenarios (including negative assertions and boundary/error paths) and repo verification gates (from `AGENTS.md`) plus any task-specific checks (avoid duplicating full repo command lists across every task); avoid brittle static-prose assertions.
3. **Pre-audit with `strict-reviewer`:** Launch one read-only `strict-reviewer` subagent (`Model: "Gemini Neon (High)"` unless overridden) following `/spec-review` criteria to audit the proposed Epic, Contracts, and DAG (missing/cyclic dependencies, parallel file overlap, shared-config/hook/worktree prerequisites, ordering traps, over-prescribed internal mechanics, implicit repo-tool assumptions, and vague acceptance criteria). Resolve all Blocker and Warning findings before presenting.
4. **Approval gate:** Present a concise summary table (Epic, waves/order, types, dependencies, touched files, key contract highlights) and wait for explicit user approval.
5. **Create in Beads:** After approval, create the Epic and child tasks via `bd create` (`--parent`, `--type`, `--priority`, `--description`, `--design`, `--acceptance`, `--deps` / `bd dep add`), verify no cycles with `bd dep cycles`, and report the created IDs and initial `bd ready` wave.
