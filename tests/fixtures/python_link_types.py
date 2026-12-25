"""Tars with one entry per type and what CPython's tarfile reads (#63).

  uv run --no-project python -I tests/fixtures/python_link_types.py
      writes python-links-gnu.tar, python-links-pax.tar and
      python-links.sexp next to this file.

The GNU tar carries a long link name in a `K' record, the pax tar in a
`linkpath' record. Each sexp entry: (:name N :type T :link L), T one of
:file :directory :symlink :hardlink :other, L the link name or nil.
Fixed mtimes, so a rerun writes the same files.
"""
import io
import pathlib
import tarfile

LONG = "target/" + "x" * 120 + ".txt"

ENTRIES = [
    ("a.txt", tarfile.REGTYPE, b"hello\n", ""),
    ("d/", tarfile.DIRTYPE, b"", ""),
    ("sym", tarfile.SYMTYPE, b"", "a.txt"),
    ("hard", tarfile.LNKTYPE, b"", "a.txt"),
    ("long-sym", tarfile.SYMTYPE, b"", LONG),
    ("fifo", tarfile.FIFOTYPE, b"", ""),
    ("chr", tarfile.CHRTYPE, b"", ""),
    ("blk", tarfile.BLKTYPE, b"", ""),
    ("c.txt", tarfile.CONTTYPE, b"cont\n", ""),
]

TYPES = {
    tarfile.REGTYPE: ":file",
    tarfile.AREGTYPE: ":file",
    tarfile.CONTTYPE: ":file",
    tarfile.DIRTYPE: ":directory",
    tarfile.SYMTYPE: ":symlink",
    tarfile.LNKTYPE: ":hardlink",
}


def build(fmt):
    buf = io.BytesIO()
    with tarfile.open(fileobj=buf, mode="w", format=fmt) as t:
        for name, kind, data, link in ENTRIES:
            info = tarfile.TarInfo(name)
            info.type = kind
            info.size = len(data)
            info.linkname = link
            info.mtime = 1700000000
            info.mode = 0o755 if kind == tarfile.DIRTYPE else 0o644
            t.addfile(info, io.BytesIO(data) if data else None)
    return buf.getvalue()


def describe(octets):
    rows = []
    with tarfile.open(fileobj=io.BytesIO(octets), mode="r:") as t:
        for m in t.getmembers():
            link = '"%s"' % m.linkname if m.issym() or m.islnk() else "nil"
            rows.append('(:name "%s" :type %s :link %s)'
                        % (m.name, TYPES.get(m.type, ":other"), link))
    return rows


def main():
    here = pathlib.Path(__file__).parent
    gnu = build(tarfile.GNU_FORMAT)
    pax = build(tarfile.PAX_FORMAT)
    (here / "python-links-gnu.tar").write_bytes(gnu)
    (here / "python-links-pax.tar").write_bytes(pax)
    assert describe(gnu) == describe(pax)
    (here / "python-links.sexp").write_text(
        "(" + "\n ".join(describe(gnu)) + ")\n", encoding="utf-8")


if __name__ == "__main__":
    main()
