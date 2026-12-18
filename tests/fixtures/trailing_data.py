"""Octets after the last bzip2 stream / gzip member, and what CPython's
bz2.decompress / gzip.decompress make of them (compression-protocol#39).

  uv run python -I tests/fixtures/trailing_data.py
      writes trailing-data.sexp next to this file.

Each entry: (:name N :algorithm A :hex H :offset O :tail T :expect E
:python-text P :python-error X). The data is one or two streams (OFFSET
octets) and a TAIL-octet tail. EXPECT is this repo's rule: :trailing when
the tail does not start a stream (zero padding included: decoded data, a
TRAILING-DATA warning), :error when it starts one (a whole header or the
first octets of one) that is cut short. P is Python's output, or nil when
it raised X. Level 9, mtime 0 and fixed payloads, so a rerun writes the
same file.
"""
import bz2
import gzip
import os

COMPRESS = {
    "bzip2": lambda b: bz2.compress(b, 9),
    "gzip": lambda b: gzip.compress(b, 9, mtime=0),
}
DECOMPRESS = {"bzip2": bz2.decompress, "gzip": gzip.decompress}


def tails(algorithm):
    junk = bytes([1, 2, 3, 4, 5])
    nxt = COMPRESS[algorithm](b"world")
    if algorithm == "gzip":
        wrong, prefix, header = b"\x1f\x00", b"\x1f", b"\x1f\x8b\x08"
    else:
        wrong, prefix, header = b"BZh0", b"BZ", b"BZh9"
    return [
        ("junk", junk, ":trailing"),
        ("zeros", bytes(7), ":trailing"),
        ("zeros+junk", bytes(3) + junk, ":trailing"),
        ("wrong-magic", wrong, ":trailing"),
        ("magic-prefix", prefix, ":error"),
        ("header-only", header, ":error"),
        ("cut-stream", nxt[:12], ":error"),
    ]


def main():
    out = [";; trailing_data.py: tails after the last stream, bz2 / gzip .decompress output"]
    entries = []
    for algorithm in ("bzip2", "gzip"):
        comp = COMPRESS[algorithm]
        bases = {"one": comp(b"hello "), "two": comp(b"hello ") + comp(b"world")}
        for base_name, base in bases.items():
            for tail_name, tail, expect in tails(algorithm):
                data = base + tail
                try:
                    text, error = DECOMPRESS[algorithm](data).decode("ascii"), None
                except Exception as e:  # recorded, not raised
                    text, error = None, type(e).__name__
                entries.append(
                    '(:name "%s %s+%s" :algorithm :%s :hex "%s" :offset %d :tail %d'
                    ' :expect %s :python-text %s :python-error %s)'
                    % (algorithm, base_name, tail_name, algorithm, data.hex(), len(base),
                       len(tail), expect,
                       '"%s"' % text if text is not None else "nil",
                       '"%s"' % error if error else "nil"))
    out.append("(" + "\n ".join(entries) + ")")
    path = os.path.join(os.path.dirname(os.path.abspath(__file__)), "trailing-data.sexp")
    with open(path, "w", encoding="utf-8") as f:
        f.write("\n".join(out) + "\n")


if __name__ == "__main__":
    main()
