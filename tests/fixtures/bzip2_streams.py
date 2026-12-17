"""bzip2 streams joined end to end and CPython's bz2.decompress on them
(compression-protocol#34).

  uv run python -I tests/fixtures/bzip2_streams.py
      writes bzip2-streams.sexp next to this file.

Each entry: (:name N :hex H :python-text T), T being what bz2.decompress
returns for the bytes (pbzip2 and `cat a.bz2 b.bz2` make such files).
Level 9 and fixed payloads, so a rerun writes the same file.
"""
import bz2
import os

CASES = {
    "two": [b"hello ", b"world"],
    "three-with-empty": [b"a", b"", b"bc"],
    "three": [b"one ", b"two ", b"three"],
}


def main():
    out = [";; bzip2_streams.py: bzip2 streams joined end to end, bz2.decompress output"]
    entries = []
    for name, parts in CASES.items():
        data = b"".join(bz2.compress(p, 9) for p in parts)
        text = bz2.decompress(data)
        assert text == b"".join(parts)
        entries.append('(:name "%s" :hex "%s" :python-text "%s")'
                       % (name, data.hex(), text.decode("ascii")))
    out.append("(" + "\n ".join(entries) + ")")
    path = os.path.join(os.path.dirname(os.path.abspath(__file__)), "bzip2-streams.sexp")
    with open(path, "w", encoding="utf-8") as f:
        f.write("\n".join(out) + "\n")


if __name__ == "__main__":
    main()
