---
name: follow-up-code-review
description: Follow-up read-only review of committed fixes after an earlier code review. Only activate when explicitly invoked via /follow-up-code-review.
---

Focused read-only follow-up review of committed fixes.

## Scope

- Check `git status --porcelain`: if uncommitted changes exist and the user did not ask to review uncommitted code, stop and ask the user to commit first.
- Inspect the user-specified commit/range, or `git diff <last-reviewed-sha>..HEAD` (falling back to `git show HEAD` if no prior commit is in context).
- Reuse loaded context; only re-read changed files (or `AGENTS.md` if present and missing from context).

## Criteria

- Confirm every accepted Blocker and Warning is fixed and covered by a regression test.
- Audit only newly changed lines for regressions, weakened assertions, or skippable checks.
- Respect skipped items; do not raise new Nits on untouched code.

## Output

- Report only **Blocker** or **Warning** findings (`path:line`, issue, minimal fix), or reply `LGTM` with updated residual untested risks.
