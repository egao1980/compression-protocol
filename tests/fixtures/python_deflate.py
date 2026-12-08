"""CPython zipfile reference for compression-protocol#23 (deflate + DOS dates).

  uv run python -I tests/fixtures/python_deflate.py gen
      writes python-deflate.zip (ZIP_DEFLATED, set date_time) and
      python-deflate.sexp (zipfile's view of it: the expected values).
  uv run python -I tests/fixtures/python_deflate.py dump FILE.zip
      prints zipfile's view of FILE.zip in the same sexp shape
      (tests run it on the Lisp writer's output when uv is on PATH).
"""
import os
import sys
import zipfile

ENTRIES = [
    ("a.txt", b"hello deflate\n" * 50, zipfile.ZIP_DEFLATED, (2024, 5, 17, 13, 45, 30)),
    ("empty.txt", b"", zipfile.ZIP_DEFLATED, (1980, 1, 1, 0, 0, 0)),
    ("dir/café.xml", "<x>ü</x>".encode() * 100, zipfile.ZIP_DEFLATED,
     (2107, 12, 31, 23, 59, 58)),
    ("bin.dat", bytes(range(256)) * 4, zipfile.ZIP_DEFLATED, (2000, 2, 29, 12, 0, 0)),
    ("stored.txt", b"plain", zipfile.ZIP_STORED, (1999, 12, 31, 23, 59, 58)),
]


def lisp_string(s):
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def view(path):
    """zipfile's view: one plist per entry. testzip() checks every CRC."""
    with zipfile.ZipFile(path) as z:
        bad = z.testzip()
        if bad is not None:
            raise SystemExit(f"bad CRC: {bad}")
        out = []
        for info in z.infolist():
            data = z.read(info)
            out.append(
                "(:name %s :method %d :crc %d :size %d :date-time (%s) :data-hex \"%s\")"
                % (lisp_string(info.filename), info.compress_type, info.CRC,
                   info.file_size, " ".join(map(str, info.date_time)), data.hex()))
        return "(" + "\n ".join(out) + ")\n"


def gen():
    here = os.path.dirname(os.path.abspath(__file__))
    zpath = os.path.join(here, "python-deflate.zip")
    with zipfile.ZipFile(zpath, "w") as z:
        for name, data, method, dt in ENTRIES:
            info = zipfile.ZipInfo(name, date_time=dt)
            info.compress_type = method
            z.writestr(info, data)
    with open(os.path.join(here, "python-deflate.sexp"), "w", encoding="utf-8") as f:
        f.write(";; zipfile's view of python-deflate.zip (python_deflate.py gen)\n")
        f.write(view(zpath))


if __name__ == "__main__":
    if sys.argv[1:] == ["gen"]:
        gen()
    elif len(sys.argv) == 3 and sys.argv[1] == "dump":
        sys.stdout.write(view(sys.argv[2]))
    else:
        raise SystemExit(__doc__)
