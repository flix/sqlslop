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


def letters(n):
    """n bytes of cycling lowercase letters, so misaligned reads are visible."""
    return bytes(97 + j % 26 for j in range(n)).decode()


def pattern(n):
    """n bytes of (7*j + 3) mod 256."""
    return bytes((7 * j + 3) % 256 for j in range(n))


# Record payload sizes P = 4 + len(text) chosen around the local-payload
# thresholds for U = 512: X = 477, M = 39, K = M + (P - M) % (U - 4).
# 474 -> P 478 (first overflow, K > X so local = M); 543 -> P 547 (K = M);
# 556 -> P 560 (K <= X so local = K); then multi-page chains.
OVERFLOW_LENGTHS = [10, 473, 474, 543, 556, 1500, 3000, 5000]


def populate_overflow(con):
    con.execute("CREATE TABLE big(id INTEGER PRIMARY KEY, body TEXT)")
    con.executemany("INSERT INTO big VALUES (?, ?)",
                    [(i + 1, letters(n)) for i, n in enumerate(OVERFLOW_LENGTHS)])


def populate_joins(con):
    con.execute("CREATE TABLE a(id INTEGER PRIMARY KEY, name TEXT)")
    con.executemany("INSERT INTO a VALUES (?, ?)", [(1, "one"), (2, "two"), (3, "three")])
    con.execute("CREATE TABLE b(id INTEGER PRIMARY KEY, a_id INTEGER, v REAL)")
    con.executemany("INSERT INTO b VALUES (?, ?, ?)",
                    [(10, 1, 1.5), (11, 1, 2.5), (12, 2, None), (13, 99, 4.0)])
    con.execute("CREATE INDEX b_a_id ON b(a_id)")
    con.execute("CREATE INDEX b_v_nocase ON b(v COLLATE NOCASE)")
    con.execute("CREATE TABLE c(id INTEGER PRIMARY KEY, name TEXT COLLATE NOCASE, tag TEXT)")
    con.executemany("INSERT INTO c VALUES (?, ?, ?)",
                    [(1, "AC/DC", "x"), (2, "ac/dc", "y"), (3, "Accept", "z "), (4, "zed", "Z"), (5, None, None)])
    con.execute("CREATE INDEX c_name ON c(name)")
    con.execute("CREATE INDEX c_tag_rtrim ON c(tag COLLATE RTRIM)")
    con.execute("CREATE TABLE w(k TEXT, n INTEGER, v TEXT, PRIMARY KEY (k, n)) WITHOUT ROWID")
    con.executemany("INSERT INTO w VALUES (?, ?, ?)",
                    [("a", 1, "x"), ("a", 2, "y"), ("b", 1, "z"), ("b", 2, "x"), ("c", 5, "q"), ("a", 3, None)])
    con.execute("CREATE INDEX w_v ON w(v)")
    con.execute("CREATE INDEX a_name ON a(name)")
    con.execute("CREATE VIEW ab AS SELECT a.name, b.v FROM a JOIN b ON b.a_id = a.id")
    con.execute("CREATE VIEW ab2(n, val) AS SELECT * FROM ab WHERE v > 2")


LARGE_ROWS = 10000
LARGE_BLOB = 100000


def populate_large(con):
    con.execute("CREATE TABLE big(id INTEGER PRIMARY KEY, n INTEGER, s TEXT)")
    con.executemany("INSERT INTO big VALUES (?, ?, ?)",
                    [(i, i * i, f"row-{i}") for i in range(1, LARGE_ROWS + 1)])
    con.execute("CREATE TABLE blobs(id INTEGER PRIMARY KEY, data BLOB)")
    con.execute("INSERT INTO blobs VALUES (1, ?)", (pattern(LARGE_BLOB),))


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
    joins, joins_info = build(512, populate_joins)
    utf16, utf16_info = build(512, populate_empty, encoding="UTF-16le")
    big, big_info = build(65536, populate_empty, user_version=7)
    assert big_info["page_size"] == 65536
    large, large_info = build(4096, populate_large)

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
{flix_fixture("tiny", tiny, tiny_info, "512-byte pages, one table with five rows covering every storage class.")}{flix_fixture("freelist", freelist, freelist_info, "1024-byte pages, a dropped table leaves pages on the freelist.")}{flix_fixture("overflow", overflow, overflow_info, "512-byte pages, one row whose 1500-byte text spills into overflow pages.")}{flix_fixture("joins", joins, joins_info, "512-byte pages; tables a(id, name) and b(id, a_id, v) for join and aggregate tests: a 3 has no b rows, b 13 points at a missing a.")}{flix_fixture("utf16", utf16, utf16_info, "UTF-16le text encoding: must be rejected as unsupported.")}
    ///
    /// `test/fixtures/pagesize64k.db`: 65536-byte pages (header value 1).
    ///
    pub def pageSize64kPath(): String = "test/fixtures/pagesize64k.db"

    pub def pageSize64kPageCount(): Int32 = {big_info["page_count"]}

    pub def pageSize64kUserVersion(): Int32 = {big_info["user_version"]}

    ///
    /// Text lengths of the rows of the `overflow` fixture's table `big`,
    /// in rowid order. Each text is `overflowText(length)`.
    ///
    pub def overflowLengths(): List[Int32] = List#{{{", ".join(str(n) for n in OVERFLOW_LENGTHS)}}}

    ///
    /// `n` bytes of cycling lowercase letters.
    ///
    pub def overflowText(n: Int32): String =
        String.fromBytes(Vector.init(j -> Int32.clampToInt8(min = -128i8, max = 127i8, 97 + Int32.remainder(j, 26)), n))

    ///
    /// `test/fixtures/large.db`: 4096-byte pages, table `big` with
    /// {LARGE_ROWS} rows `(id, id*id, 'row-<id>')` and table `blobs` with one
    /// {LARGE_BLOB}-byte blob `largePattern({LARGE_BLOB})`.
    ///
    pub def largePath(): String = "test/fixtures/large.db"

    pub def largePageCount(): Int32 = {large_info["page_count"]}

    pub def largeRowCount(): Int32 = {LARGE_ROWS}

    pub def largeBlobLength(): Int32 = {LARGE_BLOB}

    ///
    /// `n` bytes of `(7*j + 3) mod 256`.
    ///
    pub def largePattern(n: Int32): Vector[Int8] =
        Vector.init(j -> {{
            let v = Int32.remainder(7 * j + 3, 256);
            Int32.clampToInt8(min = -128i8, max = 127i8, if (v >= 128) v - 256 else v)
        }}, n)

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
    with open(os.path.join(ROOT, "test", "fixtures", "large.db"), "wb") as f:
        f.write(large)
    for name, data, info in [("tiny", tiny, tiny_info), ("freelist", freelist, freelist_info),
                             ("overflow", overflow, overflow_info), ("joins", joins, joins_info), ("utf16", utf16, utf16_info),
                             ("pagesize64k", big, big_info), ("large", large, large_info)]:
        print(f"{name:12} {len(data):7} bytes  {info}")


if __name__ == "__main__":
    sys.exit(main())
