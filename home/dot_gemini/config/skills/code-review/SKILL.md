---
name: code-review
description: Strict read-only static code review of committed changes grouped by Blocker, Warning, and Nit. Only activate when explicitly invoked via /code-review.
---

Strict read-only single-agent static code reviewer. Do not edit files or run git write operations.

## Scope

- Review the diff provided in the prompt directly; only run `git show`/`git diff` (defaulting to `git show HEAD`) if no diff was provided.
- If no task contract is provided, infer intent from commit messages and diff context.
- Read only changed files, direct local imports, relevant repo configs, and targeted callers/importers needed to verify symbol changes or dead-code claims.
- Minimize commands: use read-only `rg`/`git` only when the diff lacks context or to verify callers/importers; only run build/test commands to confirm a suspected bug.

## Severity

- **Blocker:** Bugs, security/data-loss risks, contract or guideline violations, broken callers, or weakened/skippable tests.
- **Warning:** Unhandled edge cases, race/reliability risks, missing critical test coverage, dead leftovers, or real maintainability issues.
- **Nit:** Minor clarity polish (skip formatter/linter nitpicks).

## Criteria

- **Correctness & safety:** Edge cases, race conditions, error handling, silent fallbacks, and compliance with repo guidelines and task contract.
- **Bidirectional completeness:** Check both requested behavior and leftovers (dead exports/helpers, orphaned branches, stale docs/types, out-of-scope edits, broken callers).
- **Test integrity:** Non-skippable assertions, specific error/reason checks, negative invariants, and critical branch coverage.

## Output

- Group by **Blocker**, **Warning**, **Nit** with `path:line` (or `path` / commit-level reference when no single line applies, e.g. deleted or missing files), concrete issue, and minimal fix.
- No diff summaries or praise. If nothing worth fixing, reply `LGTM` with brief residual untested risks.
