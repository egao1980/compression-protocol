# compression-protocol

Codecs + zip archives for [cl-stack](https://github.com/egao1980/cl-stack). HTTP still owns Content-Encoding names / `:identity`; this protocol owns bytes.

| System | Role |
|--------|------|
| `compression-protocol` | `compress` / `decompress`, stream GFs, `open-archive` (`:zip` `:tar` `:tar.gz` `:tar.bz2` `:ar`), `map-archive-stream` / `do-archive-stream` (tar and ar, sequential) |
| `compression-backend-chipz` | **Default** — chipz + salza2 for `:gzip` `:zlib` `:deflate`; chipz inflate for `:bzip2` |

`:br` / `:zstd` / `:snappy` come from `cl-stack-brotli` / `cl-stack-zstd` / `cl-stack-snappy`
(eql methods on `compress-using-algorithm`). Nick `stack-compression`.

Aliases (0.16.0, backend 0.7.0, #60): `compress`, `decompress` and `make-*-stream` map `:x-gzip` → `:gzip`, `:bz2` → `:bzip2`, `:zstandard` → `:zstd`, `:brotli` → `:br`, `:x-snappy` → `:snappy` before dispatch. A backend defines one method per algorithm; conditions name the resolved algorithm.

```lisp
(asdf:load-system "compression-backend-chipz")
(compression-protocol:decompress
 (compression-protocol:compress "hi" :algorithm :gzip)
 :algorithm :gzip)

(let ((z (compression-protocol:open-archive #p"data.zip" :format :zip)))
  (compression-protocol:read-entry z "readme.txt"))

(let ((tarball (compression-protocol:write-archive-bytes
                '(("a.txt" "hi")) :format :tar.gz)))
  (compression-protocol:read-entry
   (compression-protocol:open-archive tarball :format :tgz) "a.txt"))
```

`decompress … :max-output N` reads through the backend's decompressing stream and signals `compression-limit-exceeded` past N bytes. N is also passed to `make-decompressing-stream-using-algorithm` as `:max-output`, so a backend that allocates up front (Snappy's declared length) can refuse before allocating. Incremental backends (chipz) ignore it.

Limits (0.11.0):

- `make-decompressing-stream … :max-output N` counts the octets read in the protocol, so every backend honours it: reading octet N + 1 signals `compression-limit-exceeded`.
- `open-archive … :format :tar.gz :max-size N` (also `:tar.bz2`) inflates at most N + 1 bytes before the first header is read, then signals `compression-limit-exceeded`. `:zip` and `:tar` ignore the key; bound their entries with `read-entry … :max-size`.
- `ensure-octets` coerces octets, a string (UTF-8) or a stream to a simple octet vector; backends use it.
- Bounded `decompress … :max-output` of an octet vector reads its input in bulk (0.13.1, #45), not one octet per Gray-stream dispatch. So does a stream from `buffer-protocol:make-octet-input-stream` that a caller passes (0.16.1). Any other stream keeps the streaming rules.

gzip members (backend 0.5.0): `decompress` and the decompressing stream return every member of a gzip file (`cat a.gz b.gz`, bgzip), as Python's `gzip` does. Zero padding between members is skipped. Octets after the last member: see trailing data below.

bzip2 streams (backend 0.5.1): `decompress` and the decompressing stream return every stream of a bzip2 file joined end to end (`cat a.bz2 b.bz2`, pbzip2), as Python's `bz2` does; `:max-output` counts all of them. Octets after the last stream: see trailing data below.

Trailing data (0.12.0, backend 0.6.0, #39): octets after the last gzip member or bzip2 stream that do not start another one (zero padding too) are trailing data. `gzip` and `bzip2` warn and carry on; so does the default here.

With `compression-backend-chipz` 0.6.1, the same policy applies after the first zlib or raw deflate stream. Any suffix counts, including zero padding or another compressed stream. Pass `:trailing-data :ignore` for inputs with intentional padding.

- Default (`:trailing-data :warn`): `warn` a `trailing-data-warning`, inside a `continue` restart, then return the decoded data. Unhandled, it prints to `*error-output*`. A `handler-bind` sees it; `muffle-warning` or `continue` return the data with nothing printed. A `handler-case` on `compression-error` does not catch it (it is a warning), so such a caller gets the data.
- `:trailing-data :error`: signal `trailing-data-error`, a `compression-error`. `:ignore`: return the data, no condition. On `decompress` (with or without `:max-output`) and `make-decompressing-stream`.
- Readers (on the `trailing-data` mixin of both): `trailing-data-offset` (where the junk starts in the compressed input), `trailing-data-count` (octets seen, at most `+trailing-data-count-limit+`, 65536: an endless source is not read to its end), `trailing-data-algorithm`.
- Still a hard `compression-error`: a later stream that starts (its magic, or the first octets of it at the end) and is cut short or corrupt.
- Backends: call `signal-trailing-data` (algorithm, offset, count) and end the output there. The backend GFs' lambda lists do not change; the policy is applied by `decompress` and the stream wrapper.

```lisp
(handler-bind ((compression-protocol:trailing-data-warning
                 (lambda (c)
                   (log-it (compression-protocol:trailing-data-offset c))
                   (muffle-warning c))))
  (compression-protocol:decompress bytes :algorithm :bzip2))
```

Parity (`tests/fixtures/trailing_data.py`, 28 cases): 22 agree with CPython's `bz2` / `gzip.decompress` (data where Python returns data; an error where Python raises and a stream starts). The 6 others are gzip junk after the last member: Python raises `BadGzipFile`, here the default warns and returns the data (`:error` to refuse).

The chipz backend's decompressing streams (and so bounded `decompress`) work on SBCL, CCL, ECL and ABCL. ABCL needs chipz 0.8.5 (backend 0.4.2); CI runs the suite on ABCL.

ZIP method 0 (stored) and 8 (deflate via the codec GFs). ustar read/write; `:tar.gz` / `:tgz` wrap gzip.

Tar entry names (0.7.0):

- Names are UTF-8 bytes, read back as UTF-8 (ISO-8859-1 if not valid UTF-8). A 100-byte name fills the field with no NUL.
- Over 100 bytes: ustar prefix (≤155) + `/` + name (≤100), split in bytes. Still too long: `:tar` adds a pax `path` record, `:ustar` signals `tar-name-error`.
- Empty names, NUL or surrogates signal `tar-name-error` before the header is written. `use-value` retries with another name.
- The reader takes pax `path` / `size` and GNU `L` long names (bsdtar, GNU tar, Python `tarfile`).
- Zip names that are not ASCII set general-purpose bit 11 (UTF-8). `:bzip2` decompress only (no Lisp compressor). `:xz` stays overlay/unsupported.

ZIP64 (0.8.0):

- The reader takes ZIP64 end records and extra fields (sizes, offsets, entry counts past 16/32 bits), as written by Python's `zipfile`, Info-ZIP and bsdtar.
- `write-archive-bytes … :zip64` — `:auto` (default) writes ZIP64 records only where a size or offset reaches 4 GiB or there are 65,535+ entries; `t` always; `nil` signals `archive-error` there. Before 0.8.0 the writer masked those values and wrote a corrupt archive.

Zip write: deflate and dates (0.10.0):

- `write-archive-bytes … :method :deflate` writes method 8 entries through the deflate backend (zipfile `ZIP_DEFLATED`). Default `:stored`.
- `:date` is a universal time, read as UTC. Default 1980-01-01 00:00, so output stays deterministic. Odd seconds round down; years outside 1980–2107 signal `archive-error`.
- Both keys are archive-wide defaults. An entry overrides them: `("a.xml" data :method :stored :date ut)`.
- `archive-entry-date` reads an entry's DOS date/time back as a universal time (UTC), or NIL when it is not a valid date.
- Tests: CPython `zipfile` fixture (`tests/fixtures/python_deflate.py`). 5 of 5 entries agree both ways; with `uv` on PATH the tests also run `zipfile` on our output.

Tar modes (0.14.0, #47):

- A tar entry may add `:mode`: `("bin/run" data :mode #o755)`. Default `#o644`, `#o755` for a directory, as before. Outside 0 to `#o7777777` signals `archive-error`.
- `archive-entry-mode` reads the header's mode back (NIL for zip entries).

Tar dates (0.14.0, #50):

- `write-archive-bytes … :format :tar` (`:ustar`, `:tar.gz`) honours `:date`, archive-wide and per entry, as zip does. Default 1980-01-01 00:00, so two writes of the same entries are equal; before 0.14.0 tar stamped the current time. Dates before 1970 signal `archive-error`.
- `archive-entry-date` returns a tar entry's mtime (pax `mtime` when present) as a universal time. Before 0.14.0 it decoded the mtime as DOS bit fields (wrong date or NIL). `archive-entry-dos-date` / `-dos-time` are 0 on tar entries.

Streaming tar (0.15.0, #48): walk a tar from a non-seekable source, one entry at a time, without holding an entry or the archive.

```lisp
(compression-protocol:do-archive-stream ((entry stream) #p"layer.tar.gz" :format :tar.gz)
  (format t "~a ~d~%" (compression-protocol:archive-entry-name entry)
          (compression-protocol:archive-entry-uncompressed-size entry)))
```

- `(map-archive-stream function source &key (format :tar) max-size)` calls FUNCTION with an `archive-entry` and a binary input stream over its data, in archive order; returns NIL. `do-archive-stream` is the macro form.
- SOURCE: a binary input stream (read forward only, never closed), a pathname or namestring (opened and closed by the call), or an octet vector. FORMAT: the tar names of `open-archive`, or `:ar` (0.17.0); gzip / bzip2 go through `make-decompressing-stream`.
- The entry stream gives the entry's octets, then EOF (`read-byte`, `read-sequence`, `stream-read-available`); it is valid only during the call, and what is left unread is skipped. Closing it leaves the source open. Directories get an empty stream.
- Same entries and refusals as `open-archive` on the same bytes. Data cut short: `archive-error`. `:max-size N`: a larger entry signals `compression-limit-exceeded` before FUNCTION sees it, with restarts `skip-entry` (skip it, keep walking; 0.16.0, #62) and `continue` (hand it out anyway). `:zip` and unknown formats: `archive-error`.

Tar entry types (0.16.0, #63):

- `archive-entry-type`: `:file`, `:directory`, `:symlink`, `:hardlink` or `:other` (FIFO, device, unknown typeflag); NIL for zip entries. Before 0.16.0 links read as empty files.
- `archive-entry-link-name`: a link's target (ustar field, GNU `K` long link, pax `linkpath`), else NIL.
- Same on `open-archive` and `do-archive-stream`. Tests: CPython `tarfile` fixtures (`tests/fixtures/python_link_types.py`), GNU and pax: 9 of 9 entries agree on both paths.

ar archives (0.17.0, #66): the common `ar` format as `dpkg-deb` writes it, for `.deb` packages.

```lisp
(compression-protocol:write-archive-bytes
 `(("debian-binary" ,(format nil "2.0~%"))
   ("control.tar.gz" ,control)
   ("data.tar.gz" ,data))
 :format :ar)
```

- Entries: `(name data &key mode date uid gid)`. Defaults: mode `#o644`, the archive's `:date` (1980-01-01 00:00), uid and gid 0, so two writes of the same entries are equal. A value its header field cannot hold, or a `:directory`, signals `archive-error`.
- A name is 1 to 16 UTF-8 bytes with no space, `/` or control character. Otherwise `ar-name-error` (an `archive-error`; readers `ar-name-error-name`, `ar-name-error-reason`), with a `use-value` restart that takes another name. GNU `ar` itself keeps only 15 bytes of a 16-byte name written this way.
- `:long-names :gnu` or `:bsd` (0.18.0, #68) writes names of any length, spaces allowed. `:gnu` ends every name with `/` and keeps those over 15 bytes in the `//` table. `:bsd` writes `#1/N` and puts a name over 15 bytes, or with a space, before the data. Leave it `nil` (default) for a `.deb`: a name `dpkg` would not accept is then still an error. A name starting with `__.SYMDEF` is always refused (0.18.0), because readers drop it as a symbol table.
- `open-archive`, `read-entry`, `map-archive-stream` and `do-archive-stream` take `:ar`. They also read GNU long names (`//` table) and BSD ones (`#1/N`), and skip a GNU or BSD symbol table (`/`, `__.SYMDEF`). Thin archives signal `archive-error`.
- Not written: symbol tables, thin archives.
- Tests: a `dpkg-deb` package rewritten from its members is byte-identical (`tests/fixtures/ar_fixtures.sh`). Where the tools are on PATH, `ar` lists and extracts our output, we read `ar rcS` output, and `dpkg-deb --info` / `--contents` accept a `.deb` built here. With `:long-names :gnu` a GNU `ar rcD` archive is rewritten byte for byte, apart from the mode field, where GNU `ar` leaves out the file type bits; GNU `ar` reads both conventions and Apple's `ar` reads `:bsd`. The CI job `test-ar` requires both tools.
Internals (0.14.0, backend 0.6.2): archive writers and `ensure-octets` / bounded `decompress` collect octets in bulk through `buffer-protocol` (#52); zip records are declared once for reader and writer (#53); the Gray wrapper streams share one base (#51); the chipz backend declares each algorithm in one form (#56). Output bytes are unchanged.

CRC-32 (0.9.0): `(crc32 octets &key start end crc)` is the zip / gzip / `zlib.crc32` checksum. `:crc` continues a running value.

## Damaged data

Callers handle one type, `compression-error`, as Python code catches `zlib.error` / `BadZipFile`:

- Data the chipz backend cannot decode signals `compression-error`; `compression-error-cause` is chipz's own condition. This holds for `decompress` (with or without `:max-output`) and for decompressing streams.
- `open-archive` / `read-entry` on a zip signal `archive-error` (a `compression-error`) for a record that runs past the end of the data, a bad signature, a ZIP64 marker without its extra field or an unsupported method.
- Tar numeric fields (size, checksum, mtime, pax `size` and record lengths) are unsigned digits only, or GNU base-256; anything else, and a negative size, signals `archive-error` (0.11.0).
- `read-entry` checks each zip entry's length and CRC-32 against the central directory, as `zipfile` does (`BadZipFile: Bad CRC-32`). A mismatch signals `archive-error` with a `continue` restart that returns the bytes anyway.
- `read-entry … :max-size N` signals `compression-limit-exceeded` for an entry larger than N bytes, and inflates at most N + 1 bytes even when the header understates the size (zip bombs). Without it, as in `zipfile`, there is no bound.
- A zip entry name is UTF-8 when it decodes (or when bit 11 says so); otherwise ISO-8859-1, where `zipfile` uses CP437 (encoding-protocol has no CP437 yet: egao1980/encoding-protocol#4).
- Damaged `:bzip2`, `:gzip`, `:zlib` and `:deflate` data fails or decodes as CPython's `bz2` / `zlib` do: 933 of 933 damaged streams agree (truncated, bad magic, bad block and stream CRCs, bad ISIZE, random bit flips; `tests/fixtures/damaged_streams.py`). Needs chipz 0.8.4 (backend 0.4.1). Raw `:deflate` has no checksum, so some damage still decodes to other bytes, as in zlib; in a zip the CRC-32 check catches it.

## License

MIT — see [LICENSE](LICENSE).
