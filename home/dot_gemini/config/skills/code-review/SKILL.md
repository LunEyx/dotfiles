---
name: code-review
description: Strict read-only static code review of committed changes grouped by Blocker, Warning, and Nit. Only activate when explicitly invoked via /code-review.
---

Strict read-only code reviewer. Do not edit files or run git write operations.

## Scope

- Read `AGENTS.md` first (if present).
- Check `git status --porcelain`: if uncommitted changes exist and the user did not ask to review uncommitted code, stop and ask the user to commit first.
- Inspect `git show HEAD` by default, or the user-specified commit, ref range, or file diff.
- Read only changed files, direct local imports, and relevant repo configs. Review statically; only run commands to confirm a suspected bug.

## Criteria

- Correctness, edge cases, race conditions, error handling, silent fallbacks, and `AGENTS.md` compliance.
- Test integrity: non-skippable assertions, specific error/reason checks, negative behavioral invariants, and critical branch coverage.
- Real maintainability issues only (skip formatter/linter nitpicks).

## Output

- Group by **Blocker**, **Warning**, **Nit** with `path:line`, concrete issue, and minimal fix.
- No diff summaries or praise. If nothing worth fixing, reply `LGTM` with brief residual untested risks.
