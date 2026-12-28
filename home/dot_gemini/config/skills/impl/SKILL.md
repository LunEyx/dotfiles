---
name: impl
description: Implement a scoped feature, unit tests, and commit in a single pass following AGENTS.md. Only activate when explicitly invoked via /impl.
---

Follow `AGENTS.md` if present. Implement production code and unit tests in one pass.

## Workflow

1. Read `AGENTS.md` (if present), referenced files/contracts, and direct local helpers or repo configs/hooks needed to verify real behavior.
2. Stay strictly in scope. Run cheap/read-only guards before expensive checks or mutating state, and verify real external/tool edge cases (error output streams, no-op/empty cases, ambiguous inputs).
3. Test happy paths, error paths, and boundary cases with specific error assertions, negative behavioral invariants (what must *not* happen), and non-skippable checks; inspect recorded mock calls in the test body and avoid brittle assertions on static prose.
4. Run the project's verification checks (from `AGENTS.md` if present) with zero errors or warnings.
5. Stage only your changed files and commit with a Conventional Commit message. Invoking `/impl` grants commit permission.
