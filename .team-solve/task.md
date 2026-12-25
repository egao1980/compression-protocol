---
system: compression-protocol
test-system: compression-protocol/tests
brief: docs/tar-stream.md
---

# compression-protocol#48: stream tar entries

Implement `map-archive-stream` and `do-archive-stream` in `src/` (export both from `compression-protocol`) as `docs/tar-stream.md` says, so `tests/tar-stream-test.lisp` passes with every other test still green.

- Read the source sequentially; never hold an entry or the archive whole.
- Reuse the tar header parsing in `src/tar.lisp` (share it with `%open-tar-archive` instead of copying it).
- Conditions from the protocol's tree (`archive-error`, `compression-limit-exceeded`, `compression-error`).
- Bump `compression-protocol` to 0.15.0 and add a README section.
- Final check: `cl-repo test --system compression-protocol` in a fresh image.
- Test CI is on demand (user, 2026-12-24): verify locally, do not dispatch or wait for test workflows.
