# sqlslop

A read-only SQLite 3 engine written in pure [Flix](https://flix.dev) (0.79.0),
no Java interop. It opens unmodified SQLite database files; the goal is to run
`SELECT` queries against them. See [PLAN.md](PLAN.md) for the architecture and
milestones.

## Status

| Milestone | State |
|---|---|
| M0 `Bytes` decoders, fixture generator | done |
| M1 `Header`, `Pager` effect and handlers, `sqlslop info` | done |
| M2 records, table b-tree scan, `sqlite_schema` | next |

## Usage

```
java -jar flix.jar run -- info test/fixtures/Chinook_Sqlite.sqlite
```

```
file                 test/fixtures/Chinook_Sqlite.sqlite
file size            1067008 bytes
page size            1024
reserved bytes/page  0
usable bytes/page    1024
page count           1042
freelist pages       199
freelist trunk page  8
text encoding        UTF-8
file format          write 1 / read 1 (rollback journal)
schema cookie        64
schema format        4
user version         0
application id       0
change counter       31278
auto vacuum          none
default cache size   0
written by sqlite    3.36.0
```

`sqlslop --help` and `sqlslop --version` are the only other commands so far.
Exit status is 1 when the database cannot be opened and 2 for bad arguments.
Only UTF-8 databases are accepted; UTF-16 files are rejected with a clear
error.

## Layout

```
src/SqlSlop.flix            parent module, version string
src/SqlSlop/SqlError.flix   SqlError enum: Io | Corrupt | Unsupported | Parse | Runtime
src/SqlSlop/Fail.flix       eff Fail { fail(e: SqlError): Void } and Fail.toResult
src/SqlSlop/Bytes.flix      big-endian ints, SQLite varints, IEEE 754 binary64 (pure Flix)
src/SqlSlop/Header.flix     the 100-byte database header
src/SqlSlop/Pager.flix      eff Pager { header(), page(n) }; runWithBytes, runWithFileRead,
                            withCache and withCounting middleware
src/SqlSlop/Cli.flix        command line
src/Main.flix               entry point
tools/mkfixtures.py         generates test/Fixtures.flix and test/fixtures/pagesize64k.db
tools/fetch_chinook.sh      re-downloads the Chinook reference database and checks its SHA-256
test/                       @Test suites and fixtures
```

Code above the pager never touches the file: it performs `Pager.page(n)`
and a handler decides where the bytes come from. `runWithBytes` serves pages
from an in-memory vector, `runWithFileRead` loads a file once through the
standard `FileRead` effect, and errors are raised with the `Fail` effect and
turned into a `Result` at the boundary:

```flix
let result = run {
    Pager.header()
} with Pager.runWithFileRead(path)
  with Fail.toResult;
```

## Tests

```
java -jar flix.jar check
java -jar flix.jar test
```

Three kinds of tests:

- Hermetic unit tests over hex-embedded databases from `tools/mkfixtures.py`
  (Python's built-in `sqlite3`), which also records the `PRAGMA` values the
  Flix code must reproduce, plus IEEE 754 and varint vectors.
- Files under `test/fixtures/` read through `FileRead`
  (`pagesize64k.db` for 65536-byte pages).
- The unmodified Chinook database (`test/fixtures/Chinook_Sqlite.sqlite`,
  MIT, from `lerocha/chinook-database` v1.4.5), a file written by SQLite
  itself with freelist pages, autoindexes and table-level constraints.

Regenerate fixtures with `python3 tools/mkfixtures.py` from the repository
root.
