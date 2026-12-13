"""Damaged bzip2 / gzip / zlib / deflate streams and CPython's verdict on each
(compression-protocol#8).

  uv run python -I tests/fixtures/damaged_streams.py
      writes damaged-streams.sexp next to this file.

Each entry: (:algorithm A :name N :python :ok|:error :hex H
[:output-size S :output-crc32 C]). :python is what bz2.decompress /
zlib.decompress does with the bytes; for :ok, S and C are the length and
CRC-32 of what it returned. The damage is deterministic (fixed seed), so a rerun
writes the same file.
"""
import bz2
import os
import random
import zlib

PAYLOADS = {
    "hello": b"hello\n",
    "text": b"".join(b"%d bottles of beer on the wall\n" % i for i in range(60)),
    "random": random.Random(8).randbytes(200),
    "runs": b"a" * 300 + b"b" * 5 + b"c" * 1000 + bytes(range(256)) + b"\0" * 4000,
    # Two bzip2 blocks at level 1 (a block holds 100k after the first RLE).
    "two-blocks": b"line of a long log\n" * 7000,
}

EOS_MAGIC = 0x177245385090


def bits_of(data):
    return int.from_bytes(data, "big"), len(data) * 8


def flip_bit(data, bit):
    out = bytearray(data)
    out[bit // 8] ^= 0x80 >> (bit % 8)
    return bytes(out)


def xor_byte(data, i, mask=0x5A):
    out = bytearray(data)
    out[i] ^= mask
    return bytes(out)


def set_byte(data, i, value):
    out = bytearray(data)
    out[i] = value
    return bytes(out)


def bz2_eos_bit(data):
    """Bit offset of the end-of-stream magic (it is not byte-aligned)."""
    n, width = bits_of(data)
    for off in range(width - 48, -1, -1):
        if (n >> (width - off - 48)) & ((1 << 48) - 1) == EOS_MAGIC:
            return off
    raise ValueError("no end-of-stream magic")


def bz2_cases(name, good):
    yield "intact", good
    for end in sorted({4, 10, 14, 20, len(good) // 2, len(good) - 5, len(good) - 1}):
        if 0 < end < len(good):
            yield "truncated-%d" % end, good[:end]
    yield "bad-magic", set_byte(good, 0, ord("C"))
    yield "bad-level-0", set_byte(good, 3, ord("0"))
    yield "bad-level-colon", set_byte(good, 3, ord(":"))
    for i in range(4, 10):
        yield "bad-block-magic-%d" % i, xor_byte(good, i)
    for i in range(10, 14):
        yield "bad-block-crc-%d" % i, xor_byte(good, i)
    yield "randomised-bit", flip_bit(good, 14 * 8)
    eos = bz2_eos_bit(good)
    for k in (0, 20, 47):
        yield "bad-eos-magic-bit-%d" % k, flip_bit(good, eos + k)
    for k in (0, 13, 31):
        yield "bad-stream-crc-bit-%d" % k, flip_bit(good, eos + 48 + k)
    if name == "hello":
        for i in range(14, len(good)):
            yield "xor-5a-%d" % i, xor_byte(good, i)
    rng = random.Random("bzip2-" + name)
    for k in range(30):
        bit = rng.randrange(32, len(good) * 8)
        yield "flip-bit-%d" % bit, flip_bit(good, bit)
    for k in range(15):
        i = rng.randrange(4, len(good))
        yield "random-byte-%d" % i, set_byte(good, i, rng.randrange(256))


def zlib_cases(algorithm, name, good):
    yield "intact", good
    for end in sorted({1, 2, 5, 10, len(good) // 2, len(good) - 4, len(good) - 1}):
        if 0 < end < len(good):
            yield "truncated-%d" % end, good[:end]
    if algorithm == "gzip":
        yield "bad-magic", set_byte(good, 0, 0x1E)
        yield "bad-method", set_byte(good, 2, 7)
        for i in range(len(good) - 8, len(good)):
            yield "bad-trailer-%d" % i, xor_byte(good, i)
    elif algorithm == "zlib":
        yield "bad-header-check", xor_byte(good, 1, 1)
        yield "bad-method", set_byte(good, 0, 0x77)
        for i in range(len(good) - 4, len(good)):
            yield "bad-adler-%d" % i, xor_byte(good, i)
    else:
        yield "reserved-block-type", set_byte(good, 0, good[0] | 0x06)
    rng = random.Random(algorithm + "-" + name)
    for k in range(25):
        bit = rng.randrange(0, len(good) * 8)
        yield "flip-bit-%d" % bit, flip_bit(good, bit)
    for k in range(10):
        i = rng.randrange(0, len(good))
        yield "random-byte-%d" % i, set_byte(good, i, rng.randrange(256))


WBITS = {"gzip": 31, "zlib": 15, "deflate": -15}


def compress(algorithm, data):
    if algorithm == "bzip2":
        return bz2.compress(data, 1 if data is PAYLOADS["two-blocks"] else 9)
    c = zlib.compressobj(9, zlib.DEFLATED, WBITS[algorithm])
    return c.compress(data) + c.flush()


def verdict(algorithm, data):
    try:
        if algorithm == "bzip2":
            return bz2.decompress(data)
        return zlib.decompress(data, WBITS[algorithm])
    except (OSError, EOFError, ValueError, zlib.error):
        return None


def main():
    here = os.path.dirname(os.path.abspath(__file__))
    lines = []
    seen = set()
    for algorithm in ("bzip2", "gzip", "zlib", "deflate"):
        for name, payload in PAYLOADS.items():
            if algorithm != "bzip2" and name == "two-blocks":
                continue
            good = compress(algorithm, payload)
            gen = (bz2_cases(name, good) if algorithm == "bzip2"
                   else zlib_cases(algorithm, name, good))
            for case, data in gen:
                key = (algorithm, data)
                if key in seen:
                    continue
                seen.add(key)
                out = verdict(algorithm, data)
                entry = '(:algorithm :%s :name "%s/%s" :python %s :hex "%s"' % (
                    algorithm, name, case, ":error" if out is None else ":ok", data.hex())
                if out is not None:
                    entry += " :output-size %d :output-crc32 %d" % (len(out), zlib.crc32(out))
                lines.append(entry + ")")
    with open(os.path.join(here, "damaged-streams.sexp"), "w") as f:
        f.write(";; damaged_streams.py: damaged streams and CPython's verdict on each\n(")
        f.write("\n ".join(lines))
        f.write(")\n")
    print(len(lines), "entries")


if __name__ == "__main__":
    main()
