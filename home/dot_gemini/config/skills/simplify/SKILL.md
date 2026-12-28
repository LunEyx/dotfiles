---
name: simplify
description: Behavior-preserving post-session or post-epic cleanup to remove duplication, dead code, and over-nested flow, then verify and commit. Only activate when explicitly invoked via /simplify.
---

Simplify recently changed code after a session, multi-round review loop, or epic without changing external behavior.

## Scope

- Default target: `git diff <base>...HEAD` (using the repo's base branch, e.g. `main`; or `git show HEAD` if already on `<base>`), or user-specified commits/files.
- Read target changed files and direct local callers needed to verify safety.
- If any target file has uncommitted edits, stop and ask before modifying. Dirty files do not block `read-only` mode.

## Workflow

1. Audit the target diff/files for duplicated logic, dead exports/helpers, and over-nested flow while preserving external behavior. If `read-only` mode was requested, stop here after listing concrete simplifications.
2. Apply simplifications strictly within scope. Do not weaken or delete test assertions.
3. Run the repo's verification checks with zero errors or warnings. If a simplification changes behavior or causes verification/tests to fail, revert that simplification instead of editing tests or patching around it.
4. Stage only your changed files and commit following repo commit conventions (e.g. a refactor commit). Invoking `/simplify` grants commit permission.
