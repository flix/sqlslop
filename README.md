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
| M2 `Record`, table b-tree scan (leaf and interior pages), `sqlite_schema`, `tables`/`schema` commands | done |
| M3 overflow chains, rowid seek, page cache in the CLI | done |
| M4 SQL lexer/parser for `SELECT` and `CREATE TABLE/INDEX`, column binding (affinity, rowid alias) | done |
| M5 `Eval` + `Exec`: single-table `SELECT` with `WHERE`, `ORDER BY`, `LIMIT`/`OFFSET`, scalar functions; golden tests vs Python | done |
| M6 aggregates, `GROUP BY`/`HAVING`, `DISTINCT`, inner/left/cross nested-loop joins | done |
| M7 index b-trees: seeks for equality prefixes and ranges, planner picks them, `explain` | done |
| M8 CLI polish: REPL, output formats, error messages with positions | next |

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

```
java -jar flix.jar run -- test/fixtures/Chinook_Sqlite.sqlite "SELECT TrackId, Name, UnitPrice FROM Track WHERE AlbumId = 1 ORDER BY TrackId LIMIT 3"
```

```
TrackId  Name                                     UnitPrice
-------  ---------------------------------------  ---------
1        For Those About To Rock (We Salute You)  0.99
6        Put The Finger On You                    0.99
7        Let's Get It Up                          0.99
```

```
java -jar flix.jar run -- tables test/fixtures/Chinook_Sqlite.sqlite   # one table name per line, sorted
java -jar flix.jar run -- schema test/fixtures/Chinook_Sqlite.sqlite   # every CREATE statement
java -jar flix.jar run -- schema test/fixtures/Chinook_Sqlite.sqlite Album
java -jar flix.jar run -- explain test/fixtures/Chinook_Sqlite.sqlite "SELECT * FROM Album al JOIN Track t ON t.AlbumId = al.AlbumId WHERE al.ArtistId = 1"
```

```
    SEARCH Album USING INDEX IFK_AlbumArtistId (ArtistId=?)
  INNER JOIN SEARCH Track USING INDEX IFK_TrackAlbumId (AlbumId=?)
PROJECT 12 columns
```

```
CREATE TABLE [Album]
(
    [AlbumId] INTEGER  NOT NULL,
    [Title] NVARCHAR(160)  NOT NULL,
    [ArtistId] INTEGER  NOT NULL,
    CONSTRAINT [PK_Album] PRIMARY KEY  ([AlbumId]),
    FOREIGN KEY ([ArtistId]) REFERENCES [Artist] ([ArtistId])
		ON DELETE NO ACTION ON UPDATE NO ACTION
);
CREATE INDEX [IFK_AlbumArtistId] ON [Album] ([ArtistId]);
```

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
src/SqlSlop/Value.flix      Value enum: Null | Integer | Real | Text | Blob
src/SqlSlop/Emit.flix       eff Emit[t] { emit(x) } with collect/count handlers
src/SqlSlop/Record.flix     record format (serial types) -> Vector[Value]
src/SqlSlop/BTree.flix      page headers, cells, overflow chains, tableScan(root) emitting
                            (rowid, payload), tableSeek(root, rowid) by binary search,
                            forEachIndexEntry(root, lower, upper) pruned in-order walk of an index
src/SqlSlop/Schema.flix     sqlite_schema entries; tableInfo/indexInfo bind columns, affinity, rowid alias
src/SqlSlop/Sql.flix        reserved words
src/SqlSlop/Sql/Token.flix  tokens with positions
src/SqlSlop/Sql/Lexer.flix  tokenizer: words, quoted identifiers ("x", `x`, [x]), numbers, 'strings', X'blobs', comments
src/SqlSlop/Sql/Ast.flix    expressions, SELECT, CREATE TABLE/INDEX, and a canonical printer
src/SqlSlop/Sql/Cursor.flix eff Cursor { peek, peekAt, position, advance } for the parser state
src/SqlSlop/Sql/Parser.flix recursive-descent parser with SQLite's precedence; errors carry positions
src/SqlSlop/Eval.flix       value semantics: storage-class order, 3-valued logic, affinity, arithmetic
                            with overflow-to-real, %!.15g real formatting, LIKE, scalar functions
src/SqlSlop/Plan.flix       binder and planner: names -> row slots across joined tables, WHERE pushdown,
                            access path per table (rowid seek, index range, scan), aggregate calls -> slots,
                            explain
src/SqlSlop/Exec.flix       push-based operators over Emit[Row]: Scan, Lookup, Filter, NestedLoop,
                            Aggregate, Sort, Project, Distinct, Limit
tools/golden.py             runs tools/golden_queries.txt through Python's sqlite3 -> test/golden/chinook.json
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

The SQL subset that runs: `SELECT [DISTINCT]` over one table or inner,
left and cross joins, `WHERE`, `GROUP BY`/`HAVING` with `count, sum, total,
avg, min, max, group_concat` (also `DISTINCT` inside them), `ORDER BY` (by
expression, alias or column number), `LIMIT`/`OFFSET`, the expression
grammar below, and the scalar functions `length, upper, lower, abs,
coalesce, ifnull, nullif, typeof, substr, instr, trim, ltrim, rtrim, round,
hex, replace, quote, min, max`. `WHERE` conjuncts are pushed to the earliest
table they can be evaluated at. Access paths, chosen per table: `rowid = k`
is a table b-tree seek; an equality prefix of an index's columns plus an
optional `<`/`<=`/`>`/`>=`/`BETWEEN` range on the next column is an index
range walk followed by a rowid seek per hit (automatic `PRIMARY KEY`
indexes included; only BINARY-collated, non-partial, ascending indexes are
used); anything else is a scan, and joins without a usable key materialise
the right table once. `sqlslop explain` shows the choice. Subqueries are
not supported. The full grammar:

```
SELECT [DISTINCT] cols FROM t [AS a] {[LEFT|INNER|CROSS] JOIN u [ON e] | , u}
[WHERE e] [GROUP BY e, ...] [HAVING e] [ORDER BY e [ASC|DESC], ...] [LIMIT n [OFFSET m]]
e: literals, t.c, unary - + NOT, || * / % + - < <= > >= = != IS [NOT] AND OR,
   IS [NOT] NULL, [NOT] IN (...), [NOT] LIKE p [ESCAPE c], [NOT] BETWEEN a AND b,
   CASE, CAST(e AS type), f(args), count(*)
CREATE TABLE with inline and table-level constraints (FOREIGN KEY, CHECK, DEFAULT,
   COLLATE, ON CONFLICT clauses are parsed and ignored), WITHOUT ROWID detected
CREATE [UNIQUE] INDEX ... ON t (cols) [WHERE e]
```

Three kinds of tests:

- Hermetic unit tests over hex-embedded databases from `tools/mkfixtures.py`
  (Python's built-in `sqlite3`), which also records the `PRAGMA` values the
  Flix code must reproduce, plus IEEE 754 and varint vectors. The `tiny`
  fixture's five rows cover every storage class; `overflow` has a row that
  needs overflow pages; `freelist` has a dropped table.
- Files under `test/fixtures/` read through `FileRead`: `pagesize64k.db`
  for 65536-byte pages and `large.db` with 10 000 rows across interior
  pages and a 100 kB blob in an overflow chain.
- The unmodified Chinook database (`test/fixtures/Chinook_Sqlite.sqlite`,
  MIT, from `lerocha/chinook-database` v1.4.5), a file written by SQLite
  itself with freelist pages, autoindexes and table-level constraints.
- Differential golden tests: every query in `tools/golden_queries.txt` is
  run by Python's `sqlite3` (`python3 tools/golden.py` writes
  `test/golden/chinook.json`) and the engine must reproduce the column
  names and every row bit-exactly, reals included. Adding a query is one
  line in that file.

Regenerate fixtures with `python3 tools/mkfixtures.py` from the repository
root.
