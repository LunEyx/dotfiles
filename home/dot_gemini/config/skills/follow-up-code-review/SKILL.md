---
name: follow-up-code-review
description: Follow-up read-only review of committed fixes after an earlier code review. Only activate when explicitly invoked via /follow-up-code-review.
---

Focused read-only follow-up review of committed fixes, run in the same session as `/code-review` (inheriting its contract, severity definitions, and prior findings).

## Scope

- Review the fix diff provided in the prompt directly; only run `git diff <last-reviewed-sha>..HEAD` (or the specified range) if no diff was provided.
- Minimize commands and reads: reuse existing session context and only read changed files or run read-only `rg`/`git` when the diff alone cannot verify a fix, regression, or caller.

## Criteria

- Confirm every accepted Blocker and Warning is fixed and covered by a regression test.
- Audit only newly changed lines for regressions, weakened assertions, skippable checks, and dead code left behind.
- Verify any Coder disputes against the cited contract/code before re-raising a finding.
- Respect skipped items; do not raise new Nits on untouched code.

## Output

- Briefly confirm resolved items in one line (e.g. `Verified fixed: ...`) when applicable.
- Report **Blocker** and **Warning** findings only, tagged `RECURRING` or `NEW` (`path:line`, issue, minimal fix), or reply `LGTM` with updated residual untested risks.
