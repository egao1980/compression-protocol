"""Write python-hello.tar.bz2: CPython tarfile (ustar) + bz2, one entry.

usage: uv run --no-project python -I tests/fixtures/python_hello_tar_bz2.py
"""
import bz2
import io
import pathlib
import tarfile

buf = io.BytesIO()
with tarfile.open(fileobj=buf, mode="w", format=tarfile.USTAR_FORMAT) as t:
    info = tarfile.TarInfo("hello.txt")
    data = b"hello\n"
    info.size = len(data)
    info.mtime = 1700000000
    info.mode = 0o644
    t.addfile(info, io.BytesIO(data))

out = pathlib.Path(__file__).with_name("python-hello.tar.bz2")
out.write_bytes(bz2.compress(buf.getvalue(), 9))
