---
name: impl
description: Implement a scoped feature, unit tests, and commit in a single pass. Only activate when explicitly invoked via /impl.
---

Implement production code and unit tests in one pass.

## Workflow

1. Read referenced files/contracts and direct local helpers or repo configs/hooks needed to verify real behavior.
2. Stay strictly in scope. Respect ordering invariants, negative invariants, and real external/tool edge cases.
3. Build behavioral tests alongside code as a vertical slice covering happy, error, and boundary paths with specific error assertions, negative invariants, and non-skippable checks.
4. Run the repo's verification checks with zero errors or warnings. Do not weaken tests, disable checks, or stack workarounds; if blocked by an unexpected repo constraint or repeated fix attempts make no progress, stop, leave uncommitted edits in place, and report the blocker.
5. After verification passes, review `git status`, `git diff`, and untracked files to remove stray debug artifacts or obvious dead code without expanding scope (re-verify if you edit).
6. Stage only your changed files and commit following repo commit conventions. Invoking `/impl` grants commit permission.
