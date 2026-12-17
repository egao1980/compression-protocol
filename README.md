# compression-protocol

Codecs + zip archives for [cl-stack](https://github.com/egao1980/cl-stack). HTTP still owns Content-Encoding names / `:identity`; this protocol owns bytes.

| System | Role |
|--------|------|
| `compression-protocol` | `compress` / `decompress`, stream GFs, `open-archive` (`:zip` `:tar` `:tar.gz` `:tar.bz2`) |
| `compression-backend-chipz` | **Default** — chipz + salza2 for `:gzip` `:zlib` `:deflate`; chipz inflate for `:bzip2` |

`:br` / `:zstd` / `:snappy` come from `cl-stack-brotli` / `cl-stack-zstd` / `cl-stack-snappy`
(eql methods on `compress-using-algorithm`). Nick `stack-compression`.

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
- `ensure-octets` coerces octets, a string (UTF-8) or a stream to a simple octet vector; backends use it. The old internal `%ensure-octets` stays as an alias until the published backends call `ensure-octets` (0.11.1, #35).

gzip members (backend 0.5.0): `decompress` and the decompressing stream return every member of a gzip file (`cat a.gz b.gz`, bgzip), as Python's `gzip` does. Zero padding after the last member is skipped; any other trailing bytes signal `compression-error`.

bzip2 streams (backend 0.5.1): `decompress` and the decompressing stream return every stream of a bzip2 file joined end to end (`cat a.bz2 b.bz2`, pbzip2), as Python's `bz2` does; `:max-output` counts all of them. Trailing bytes that are not a stream (zeros too) signal `compression-error`, where `bzip2` and Python ignore them.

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
