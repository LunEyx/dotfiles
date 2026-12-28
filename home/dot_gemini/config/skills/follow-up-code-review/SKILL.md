---
name: follow-up-code-review
description: Follow-up read-only review of committed fixes after an earlier code review. Only activate when explicitly invoked via /follow-up-code-review.
---

Focused read-only follow-up review of committed fixes.

## Scope

- Inspect the specified commit/range, or `git diff <last-reviewed-sha>..HEAD` (falling back to `git show HEAD` if no prior commit is in context).
- If any target reviewed file has uncommitted edits and reviewing uncommitted changes was not requested, stop and ask to commit first.
- Re-read only changed files and relevant contract/config context needed to verify the fixes.

## Criteria

- Confirm every accepted Blocker and Warning is fixed and covered by a regression test.
- Audit only newly changed lines for regressions, weakened assertions, skippable checks, and dead code left behind.
- Verify any Coder disputes against the cited contract/code before re-raising a finding.
- Respect skipped items; do not raise new Nits on untouched code.

## Output

- Briefly confirm resolved items in one line (e.g. `Verified fixed: ...`) when applicable.
- Report **Blocker** and **Warning** findings only, tagged `RECURRING` or `NEW` (`path:line`, issue, minimal fix), or reply `LGTM` with updated residual untested risks.
