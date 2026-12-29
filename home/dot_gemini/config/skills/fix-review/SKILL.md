---
name: fix-review
description: Fix accepted code review findings with regression tests and commit. Only activate when explicitly invoked via /fix-review.
---

Fix only the accepted code review findings.

## Workflow

1. Read the cited files/lines and relevant helpers/configs before editing. If a finding is invalid or conflicts with the contract, stop and explain why instead of applying a broken fix.
2. Edit only files required for accepted findings; skip ignored items. Prefer clean local fixes over ad-hoc patches.
3. Add or update regression tests asserting specific error codes/reasons without weakening existing assertions.
4. Iterate with targeted tests for the fix, then run the repo's full verification checks once with zero errors or warnings. Do not weaken tests, disable checks, or stack workarounds; if blocked by an unexpected repo constraint or repeated fix attempts make no progress, stop, leave uncommitted edits in place, and report the blocker.
5. Stage only your changed files and commit following repo commit conventions. Invoking `/fix-review` grants commit permission.
