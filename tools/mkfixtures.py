#!/usr/bin/env python3
"""Generate hermetic SQLite fixtures for the Flix test-suite.

Writes:
  test/Fixtures.flix          small databases as hex constants, with the
                              PRAGMA values the tests must reproduce, and
                              IEEE 754 test vectors
  test/fixtures/pagesize64k.db a database with 65536-byte pages (too big
                              for a string constant; read via FileRead)

Run from the repository root:  python3 tools/mkfixtures.py
Only Python's built-in sqlite3 module is used.
"""
import math
import os
import sqlite3
import struct
import sys
import tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
PRAGMAS = ["page_size", "page_count", "freelist_count", "schema_version",
           "user_version", "application_id", "encoding"]


def build(page_size, populate, *, user_version=0, application_id=0,
          encoding="UTF-8"):
    """Create a database in a temp dir, return (bytes, pragma dict)."""
    with tempfile.TemporaryDirectory() as d:
        path = os.path.join(d, "fixture.db")
        con = sqlite3.connect(path, isolation_level=None)   # autocommit
        con.execute(f"PRAGMA page_size = {page_size}")
        con.execute(f"PRAGMA encoding = '{encoding}'")
        con.execute("PRAGMA journal_mode = DELETE")
        con.execute("PRAGMA auto_vacuum = NONE")
        con.execute(f"PRAGMA user_version = {user_version}")
        con.execute(f"PRAGMA application_id = {application_id}")
        populate(con)
        info = {p: con.execute(f"PRAGMA {p}").fetchone()[0] for p in PRAGMAS}
        con.close()
        with open(path, "rb") as f:
            data = f.read()
    assert len(data) == info["page_count"] * info["page_size"], "file size"
    return data, info


def populate_tiny(con):
    con.execute("""CREATE TABLE t(
        id INTEGER PRIMARY KEY, name TEXT, score REAL, data BLOB, flag INTEGER)""")
    rows = [
        (1, "alpha", 0.99, b"\x00\x01\x02", 0),
        (2, "Antônio Carlos Jobim", -1.5, None, 1),
        (3, None, None, b"", None),
        (-7, "negative rowid", 1e300, b"\xff" * 4, 32767),
        (1000000, "", 5e-324, b"blob", -129),
    ]
    con.executemany("INSERT INTO t VALUES (?, ?, ?, ?, ?)", rows)


def populate_freelist(con):
    con.execute("CREATE TABLE keep(x TEXT)")
    con.execute("INSERT INTO keep VALUES ('still here')")
    con.execute("CREATE TABLE gone(x TEXT)")
    con.executemany("INSERT INTO gone VALUES (?)",
                    [("x" * 100 + str(i),) for i in range(60)])
    con.execute("DROP TABLE gone")


def populate_overflow(con):
    con.execute("CREATE TABLE big(id INTEGER PRIMARY KEY, body TEXT)")
    con.execute("INSERT INTO big VALUES (1, ?)", ("x" * 1500,))


def populate_empty(con):
    con.execute("CREATE TABLE t(x)")


FLOATS = [
    0.0, -0.0, 1.0, -1.0, 2.0, 0.5, 0.1, 0.99, 1.99, 8.99,
    3.141592653589793, 123456789.125, -2.5e-5,
    1e300, 1e-300,
    5e-324,                       # smallest subnormal
    2.225073858507201e-308,       # largest subnormal
    2.2250738585072014e-308,      # smallest normal
    1.7976931348623157e308,       # largest finite
    4.9406564584124654e-324 * 3,  # 3 * min subnormal
    float("inf"), float("-inf"), float("nan"),
]


def put_varint(v):
    """SQLite's sqlite3PutVarint, from the documented encoding: big-endian,
    7 payload bits per byte with a continuation bit, and a ninth byte that
    carries all 8 of its bits. Negative values are their 64-bit two's complement."""
    v &= (1 << 64) - 1
    if v <= 0x7F:
        return bytes([v])
    if v > 0x00FFFFFFFFFFFFFF:            # needs the 9-byte form
        out = [v & 0xFF]
        v >>= 8
        for _ in range(8):
            out.append((v & 0x7F) | 0x80)
            v >>= 7
        return bytes(reversed(out))
    out = [v & 0x7F]
    v >>= 7
    while v:
        out.append((v & 0x7F) | 0x80)
        v >>= 7
    return bytes(reversed(out))


VARINTS = [0, 1, 127, 128, 255, 256, 300, 16383, 16384, 1000000,
           (1 << 21) - 1, 1 << 21, (1 << 28) - 1, 1 << 28, 1 << 35, 1 << 42,
           1 << 49, (1 << 56) - 1, 1 << 56, (1 << 63) - 1, -1, -2, -129,
           -(1 << 63)]


def float_repr(x):
    if math.isnan(x):
        return "nan"
    if math.isinf(x):
        return "inf" if x > 0 else "-inf"
    return repr(x)


def flix_fixture(name, data, info, doc):
    hexstr = data.hex()
    assert len(hexstr) < 60000, f"{name}: hex constant too large for a JVM string"
    return f'''
    ///
    /// {doc}
    ///
    pub def {name}(): Fixture = {{
        name = "{name}",
        hex = "{hexstr}",
        pageSize = {info["page_size"]},
        pageCount = {info["page_count"]},
        freelistCount = {info["freelist_count"]},
        schemaCookie = {info["schema_version"]},
        userVersion = {info["user_version"]},
        applicationId = {info["application_id"]},
        encoding = "{info["encoding"]}"
    }}
'''


def main():
    tiny, tiny_info = build(512, populate_tiny, user_version=42,
                            application_id=0x53514C53)  # "SQLS"
    freelist, freelist_info = build(1024, populate_freelist, user_version=-1)
    assert freelist_info["freelist_count"] > 0, "freelist fixture has no free pages"
    overflow, overflow_info = build(512, populate_overflow)
    utf16, utf16_info = build(512, populate_empty, encoding="UTF-16le")
    big, big_info = build(65536, populate_empty, user_version=7)
    assert big_info["page_size"] == 65536

    varints = ",\n        ".join(
        f'("{put_varint(v).hex()}", {v}i64)' for v in VARINTS)
    floats = ",\n        ".join(
        f'("{struct.pack(">d", x).hex()}", "{float_repr(x)}")' for x in FLOATS)

    out = f'''///
/// GENERATED by tools/mkfixtures.py with SQLite {sqlite3.sqlite_version} — do not edit.
///
/// Small databases embedded as hex, with the PRAGMA values that the
/// Flix implementation must reproduce.
///
pub mod Fixtures {{

    pub type alias Fixture = {{
        name = String,
        hex = String,
        pageSize = Int32,
        pageCount = Int32,
        freelistCount = Int32,
        schemaCookie = Int32,
        userVersion = Int32,
        applicationId = Int32,
        encoding = String
    }}

    ///
    /// The decoded bytes of a fixture.
    ///
    pub def bytes(f: Fixture): Vector[Int8] = match Util.Codec.decodeHex(f#hex) {{
        case Ok(v)  => v
        case Err(m) => bug!("fixture ${{f#name}}: ${{m}}")
    }}
{flix_fixture("tiny", tiny, tiny_info, "512-byte pages, one table with five rows covering every storage class.")}{flix_fixture("freelist", freelist, freelist_info, "1024-byte pages, a dropped table leaves pages on the freelist.")}{flix_fixture("overflow", overflow, overflow_info, "512-byte pages, one row whose 1500-byte text spills into overflow pages.")}{flix_fixture("utf16", utf16, utf16_info, "UTF-16le text encoding: must be rejected as unsupported.")}
    ///
    /// `test/fixtures/pagesize64k.db`: 65536-byte pages (header value 1).
    ///
    pub def pageSize64kPath(): String = "test/fixtures/pagesize64k.db"

    pub def pageSize64kPageCount(): Int32 = {big_info["page_count"]}

    pub def pageSize64kUserVersion(): Int32 = {big_info["user_version"]}

    ///
    /// Varint test vectors as (hex encoding, value), encoded by SQLite's
    /// own algorithm transcribed into Python.
    ///
    pub def varintVectors(): List[(String, Int64)] = List#{{
        {varints}
    }}

    ///
    /// IEEE 754 binary64 test vectors as (big-endian hex, Python repr).
    /// `inf`, `-inf` and `nan` are spelled out.
    ///
    pub def floatVectors(): List[(String, String)] = List#{{
        {floats}
    }}

}}
'''
    with open(os.path.join(ROOT, "test", "Fixtures.flix"), "w") as f:
        f.write(out)
    os.makedirs(os.path.join(ROOT, "test", "fixtures"), exist_ok=True)
    with open(os.path.join(ROOT, "test", "fixtures", "pagesize64k.db"), "wb") as f:
        f.write(big)
    for name, data, info in [("tiny", tiny, tiny_info), ("freelist", freelist, freelist_info),
                             ("overflow", overflow, overflow_info), ("utf16", utf16, utf16_info),
                             ("pagesize64k", big, big_info)]:
        print(f"{name:12} {len(data):7} bytes  {info}")


if __name__ == "__main__":
    sys.exit(main())
