---
name: fix-review
description: Fix accepted code review findings with regression tests and commit. Only activate when explicitly invoked via /fix-review.
---

Fix only the review findings accepted by the user, following `AGENTS.md`.

## Workflow

1. Read `AGENTS.md` (if present) and the cited files/lines (plus relevant helpers/configs) before editing. If a finding is invalid or conflicts with the contract, stop and explain why.
2. Edit only files required for accepted findings; skip ignored items. Prefer a clean local simplification within the finding's scope over stacking ad-hoc patches.
3. Add or update regression tests asserting specific error codes/reasons without weakening existing assertions.
4. Run the project's verification checks (from `AGENTS.md` if present) with zero errors or warnings. Stop patching and report the conflict after two failed fix attempts on the same root cause (or upon hitting an unexpected repo constraint).
5. Stage only your changed files and commit with a Conventional Commit message. Invoking `/fix-review` grants commit permission.
6. In the final reply only, surface any repeatable static `(lint-candidate)` findings for follow-up automation (do not modify linter or checklist configs in the fix commit).
