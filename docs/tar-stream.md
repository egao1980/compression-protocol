# Streaming tar entries (compression-protocol#48)

Contract for the team-solve slice. Tests: `tests/tar-stream-test.lisp` (sealed). Needed by cl-repository#519: layers hold entries over 1 GB, read from a non-seekable stream.

## API (new exports of `compression-protocol`)

```lisp
(map-archive-stream function source &key (format :tar) max-size)  ; => NIL
(do-archive-stream ((entry stream) source &key format max-size) &body body)  ; macro, => NIL
```

- `source`: a binary input stream (read sequentially, never repositioned; `file-position` is not used), a pathname or namestring (opened and closed by the call), or an octet vector.
- `format`: `:tar` / `:ustar`, `:tar.gz` / `:tgz`, `:tar.bz2` / `:tbz2` / `:tbz` (the same names as `open-archive`). Gzip and bzip2 go through `make-decompressing-stream`.
- For each entry, in archive order, `function` is called with an `archive-entry` and a binary input stream over that entry's data. Directories get an empty stream.
- The `archive-entry` has the same name, size, `directory-p`, mode and date that `open-archive` reports for the same bytes (pax `path` / `size` / `mtime`, GNU `L` long names, ustar prefix). Pax `x` / GNU `L` / `g` / `K` records are consumed, never handed out.
- `do-archive-stream` is `map-archive-stream` with BODY as the function.

## The entry stream

- Element type `(unsigned-byte 8)`; `read-byte`, `read-sequence` (and `stream-read-available`) return the entry's octets, then EOF. It never reads past the entry.
- Valid only during the call. Octets the function leaves unread are skipped before the next header is read, so the function may read none, some or all.
- Closing it does not close the source. The source is never closed by the call when the caller passed a stream.
- Memory: data is copied through a fixed buffer. A 4 MB stored entry walked with a 64 KiB buffer conses under 1 MB on SBCL. No entry or archive is held whole.

## Conditions

- What `open-archive` refuses on the same bytes, the walk refuses, with the same types: a bad checksum or bad numeric field is an `archive-error`; data cut short (the source ends inside an entry's data) is an `archive-error`, signalled by the read that meets the end (or by the skip after the function returns).
- What `open-archive` accepts, the walk accepts: the source ending at a block boundary, at the end-of-archive zero block, or inside a header after the first entry ends the walk normally.
- A cut or damaged gzip / bzip2 stream: the backend's `compression-error`.
- `:max-size N`: an entry larger than N octets signals `compression-limit-exceeded` before `function` sees it (entries before it were handed out). Restarts (#62): `skip-entry` (exported; function `(skip-entry &optional condition)`) skips the entry's data and goes on with the next header; `continue` hands the entry out anyway.
- `:format :zip` and unknown formats: a `compression-error` (zip needs its central directory; use `open-archive`).

## Locked decisions

- Function + macro (the `map-` / `do-` pair), not an iterator object.
- Entry metadata is the existing `archive-entry` class and readers; no new entry class (#58 is separate).
- No write side in this slice.
- No `pkg::internal` across systems; the tests use only exports and their own helpers.
