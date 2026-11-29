# sqlslop — a read-only SQLite engine in Flix

Goal: open an unmodified SQLite 3 database file and execute `SELECT` queries
against it, in pure Flix (0.81.0). Writes, journals/WAL, and schema changes are
out of scope for now. Java interop is avoided; the only identified temptation
(IEEE 754 double decoding) is solved in pure Flix.

## 0. Status (2026-10-21)

All eight milestones are implemented and committed; `java -jar flix.jar check`
and `test` are green with 146 tests, of which 110 are golden queries against
the Chinook file that match Python's `sqlite3` bit for bit. The suite runs in
about 45 s. Section 3 marks each milestone; section 7 lists where the
implementation departed from this plan and what was learned.

## 1. Guiding constraints (verified against api.flix.dev, 0.79.0; rechecked against the 0.81.0 library)

| Need | Library fact | Consequence |
|---|---|---|
| Read the file | `Fs.FileRead.readBytes(path): Result[IoError, Vector[Int8]]`. No random-access / ranged read exists. | Load the whole file once; serve pages from memory behind our own `Pager` effect. Fine for a read-only engine. |
| Text decoding | `String.fromBytes(Vector[Int8])` (UTF-8). No UTF-16 decoder. | Support `text encoding = 1` (UTF-8) only; reject UTF-16 files with a clear error. |
| Doubles | `Float64` has no `fromBits`. | Hand-rolled binary64 decoder: sign/exponent/mantissa → `mantissa * 2^(e-1075)` via `Float64.pow`, with subnormal / Inf / NaN cases. |
| Integers | `Int8`/`Int32`/`Int64` have `bitwiseAnd`, `leftShift`, `logicalRightShift`. | Big-endian and varint decoders are straightforward; mask bytes with `0xFF` to undo sign extension. |
| Mutation | `Array`, `MutList`, `MutMap`, `MutHashMap`, `MutSet`, `MutPriorityQueue`, `Ref` in regions. | Page cache, sort buffers, group-by tables, DISTINCT sets. |
| CLI | `Sys.Env.getArgs`, `Sys.Console`, `Util.GetOpt`. | Argument parsing and REPL without interop. |
| Tests | `@Test` + `Assert`; `Fs.InMemoryFs`; `Util.Codec.decodeHex`; `Util.Json`. | Hermetic fixtures as hex constants; differential golden tests against Python's `sqlite3`. |

Flix rules to respect (from doc.flix.dev/for-llms): one declaration per module,
`pub mod A.B` lives in `src/A/B.flix` with parent `pub mod A` in `src/A.flix`,
companions first inside their module, `\` for effects, `run … with handler`,
no `do`, no nested `run`, no top-level module named `Main`. A function that
reads or writes a region `r` it is given says so with `\ Read[r]`,
`\ Write[r]` or both, never with `\ r`: 0.81.0 still accepts the old form,
flix/flix#13849 does not (BUGS.md, section 6).

## 2. Architecture

Layers, bottom to top. Each is a `pub mod SqlSlop.X` in its own file.

```
                 ┌──────────────┐
                 │   Cli / REPL │  src/SqlSlop/Cli.flix, src/Main.flix
                 └──────┬───────┘
                        │ SQL text
        ┌───────────────▼───────────────┐
        │ Sql.Lexer → Sql.Parser → Sql.Ast │  SELECT + CREATE TABLE/INDEX subset
        └───────────────┬───────────────┘
                        │ AST
        ┌───────────────▼───────────────┐
        │   Plan (binder + planner)     │  resolves names via Schema, picks access path
        └───────────────┬───────────────┘
                        │ physical plan
        ┌───────────────▼───────────────┐
        │ Exec (operators) + Eval (exprs)│  streams Row values via eff Emit[Row]
        └───────┬───────────────┬───────┘
                │ cursors       │ values
        ┌───────▼──────┐  ┌─────▼──────┐
        │    BTree     │  │   Record   │  cells, overflow, serial types → Value
        └───────┬──────┘  └────────────┘
                │ pages
        ┌───────▼──────┐  ┌────────────┐
        │    Pager     │  │   Header   │  eff Pager; 100-byte header
        └───────┬──────┘  └────────────┘
                │ bytes
        ┌───────▼──────┐
        │    Bytes     │  u8/u16/u32/u64 BE, varint, IEEE754
        └──────────────┘
```

### 2.1 `SqlSlop.Bytes` — pure decoders over `Vector[Int8]`
- `u8(i, v): Int32`, `u16be`, `u32be` (as `Int64` to avoid sign issues), `i64be`.
- `varint(i, v): (Int64, Int32)` — SQLite's 1–9 byte big-endian varint.
- `float64be(i, v): Float64` — pure IEEE 754 binary64 decoder.
- `sliceStr`, `sliceBlob` helpers.

### 2.2 `SqlSlop.Pager` — page access as an effect
```flix
pub mod SqlSlop.Pager {
    pub eff Pager {
        def pageSize(): Int32
        def pageCount(): Int32
        def page(n: Int32): Vector[Int8]   // 1-based, as in SQLite
    }
    pub def runWithBytes(bytes: Vector[Int8], f: Unit -> a \ ef): a \ ef - Pager
    pub def runWithFileRead(path: String, f: Unit -> a \ ef): Result[SqlError, a] \ (ef - Pager) + FileRead
    pub def withCache(f: Unit -> a \ ef): a \ ef   // middleware: MutMap[Int32, Vector[Int8], r] in a region
}
```
`runWithFileRead` calls `Fs.FileRead.readBytes` once and delegates to
`runWithBytes`; tests use `runWithBytes` directly with hex fixtures. Page
slices come from `Vector.slice`. A `withCache` middleware demonstrates
effect middleware and region-scoped mutation.

### 2.3 `SqlSlop.Header` — the 100-byte database header
Struct/record with: page size (value 1 ⇒ 65536), reserved bytes per page,
file-format read version, page count, first freelist page, schema cookie,
schema format, text encoding, user version. `parse: Vector[Int8] -> Result[SqlError, Header]`
validates the magic string and encoding = UTF-8.

### 2.4 `SqlSlop.BTree` — page layout and cursors
- Page header (8 bytes for leaves, 12 for interiors; page 1 starts at offset 100).
- Page types: `0x0d` table leaf, `0x05` table interior, `0x0a` index leaf, `0x02` index interior.
- Cell pointer array, cell parsing per type, rightmost pointer.
- Overflow chains: compute local payload size with SQLite's `U, P, X, M, K`
  formulas and reassemble spilled payload from the 4-byte-linked overflow pages.
- Cursors (no mutation needed; the tree is immutable):
  - `tableScan(root): Unit \ Emit[(Int64, Vector[Int8])]` — in-order DFS, emits (rowid, payload).
  - `tableSeek(root, rowid): Option[Vector[Int8]]` — descend interiors by key.
  - `indexScan(root)`, `indexSeek(root, keyPrefix)` — milestone 7.
- The "emit" style uses a polymorphic effect, `eff Emit[t] { def emit(x: t): Unit }`,
  handled by the executor, so traversal code stays flat (no CPS, no callbacks).

### 2.5 `SqlSlop.Record` — record format → values
```flix
pub enum Value { case Null, case Integer(Int64), case Real(Float64), case Text(String), case Blob(Vector[Int8]) }
```
Header-size varint, serial types 0–9 (ints of 1/2/3/4/6/8 bytes, double,
constants 0/1), `≥12 even` blobs, `≥13 odd` text. Decoded into a region
`Array[Value, r]` then frozen with `Array.toVector`. Rowid-alias columns
(INTEGER PRIMARY KEY) are stored as `Null` in the record; the schema layer
substitutes the rowid.

### 2.6 `SqlSlop.Schema` — `sqlite_schema`
Read the table b-tree rooted at page 1: rows `(type, name, tbl_name, rootpage, sql)`.
Parse each `CREATE TABLE` / `CREATE INDEX` with the shared SQL parser to get:
column names, declared types → affinity (TEXT/NUMERIC/INTEGER/REAL/BLOB),
rowid alias column, index columns. `WITHOUT ROWID` tables are detected and
rejected for now. Views are stored `SELECT`s and can be inlined cheaply later.

### 2.7 `SqlSlop.Sql.{Lexer, Ast, Parser}` — hand-written recursive descent
Tokens: identifiers (incl. `"quoted"`, `` `quoted` ``, `[quoted]`), keywords
(case-insensitive), numeric and string literals, blob literals `X'..'`,
operators, punctuation. Grammar subset:
```
SELECT [DISTINCT] result_column {, result_column}
FROM table [AS alias] { [INNER|LEFT] JOIN table [AS alias] ON expr }
[WHERE expr] [GROUP BY expr {, expr}] [HAVING expr]
[ORDER BY expr [ASC|DESC] {, …}] [LIMIT n [OFFSET m]]
expr: literals, column refs (`t.c`), unary/binary arithmetic, `||`,
      comparisons, AND/OR/NOT, IS [NOT] NULL, [NOT] LIKE, [NOT] IN (list),
      BETWEEN, CASE, CAST, function calls.
```
Plus `CREATE TABLE` / `CREATE INDEX` for the schema layer. Parser errors carry
positions for the CLI.

### 2.8 `SqlSlop.Eval` — SQLite value semantics
Three-valued logic, storage-class ordering (NULL < INTEGER/REAL < TEXT < BLOB),
numeric comparison across INTEGER/REAL, affinity conversion when comparing a
column to a literal, `LIKE` (case-insensitive ASCII, `%`/`_`), `GLOB` later.
Scalar functions: `length, upper, lower, abs, coalesce, ifnull, nullif, typeof,
substr, instr, trim, round, min/max (scalar), hex`.

### 2.9 `SqlSlop.Plan` and `SqlSlop.Exec` — planning and execution
Physical operators as an enum, interpreted by `Exec.run`:
`Scan(table) | RowidLookup(table, expr) | IndexSeek(idx, …) | Filter | Project |
NestedLoopJoin | Sort | Limit | Aggregate (hash) | Distinct`.
Execution is push-based: each operator handles `Emit[Row]` from its child and
re-emits. Blocking operators use regions: `Sort` collects into a `MutList` then
`Array.sortWith`; `Aggregate` keys a `MutHashMap[Vector[Value], Accumulators, r]`;
`Distinct` uses `MutSet`. Aggregates: `count(*)`, `count(x)`, `sum`, `avg`,
`min`, `max`, `group_concat`.

Planner rules, in order of value: `WHERE rowid = k` / `pk = k` → `RowidLookup`;
equality on an indexed column → `IndexSeek` (milestone 7); otherwise full scan.

### 2.10 Errors
`pub enum SqlError { Io(IoError), Corrupt(String), Unsupported(String), Parse(String, Int32), Runtime(String) }`
with a typed effect `eff Fail { def fail(e: SqlError): Void }` handled at the
API boundary into `Result[SqlError, a]`. Internal code stays flat instead of
threading `Result` everywhere.

### 2.11 `SqlSlop.Cli` and `Main.flix`
```
sqlslop <db>                          # REPL (Console.readln), dot-commands .tables .schema .indexes
sqlslop <db> "<sql>"                  # one-shot
sqlslop --format=table|csv|json <db> "<sql>"
```
`main(): Unit \ {Env, Console, FileRead, Exit}` wires the handlers:
`run { … } with Pager.runWithFileRead(path) with Fail.toResult …`. Output as
aligned table (default), CSV, or JSON via `Util.Json`.

## 3. Milestones

Each milestone ends with `java -jar flix.jar check && java -jar flix.jar test`
green (CI already runs both). From M1 on, every milestone also has a
checkpoint against the real reference database described in §3.1; the
"Proof" column names it.

| # | Deliverable | Proof |
|---|---|---|
| M0 ✅ | Project layout, `Bytes` module, fixture generator `tools/mkfixtures.py` (Python's built-in `sqlite3`), hex-embedded fixtures. | Unit tests: varints, big-endian ints, IEEE doubles incl. subnormals/Inf/NaN. |
| M1 ✅ | `Header`, `Pager` + handlers, `sqlslop info <db>`. | Header fields match `PRAGMA` values from the generator. Chinook: page size 1024, page count 1042, UTF-8, freelist count 199. |
| M2 ✅ | `Record`, `BTree` table-leaf scan, `sqlite_schema` listing, `.tables`/`.schema`. | Single-page fixture dumps the expected rows. Chinook: `.tables` lists the 11 tables; `sqlite_schema` has 22 rows (11 tables, 10 named `IFK_*` indexes, 1 `sqlite_autoindex_PlaylistTrack_1` with NULL `sql`). |
| M3 ✅ | Interior pages, overflow chains, rowid seek, page cache middleware. | Multi-page fixture with ≥10k rows and a 100 kB blob round-trips. Chinook: full scans return the row counts in §3.1 (e.g. `PlaylistTrack` 8715, `Track` 3503); `Track` rowid 3503 seeks in ≤ 3 page reads. |
| M4 ✅ | SQL lexer/parser for `SELECT` and `CREATE TABLE/INDEX`; schema column binding. | Parser tests; every fixture's `CREATE` statements parse. Chinook: all 22 `CREATE` statements parse, and `TrackId`, `AlbumId`, … are recognised as rowid aliases through their table-level `CONSTRAINT … PRIMARY KEY` clauses. |
| M5 ✅ | `Eval` + `Exec`: scan, `WHERE`, projection, aliases, `ORDER BY`, `LIMIT/OFFSET`, scalar functions. | Golden tests vs Python `sqlite3` output, including the Chinook single-table queries in `tools/golden_queries.txt` (reals such as `UnitPrice`, NULL `Composer`, non-ASCII artist names). |
| M6 ✅ | `GROUP BY`/`HAVING`, aggregates, `DISTINCT`, inner/left nested-loop joins, `CASE`, `IN`, `BETWEEN`, `CAST`. | Extended golden suite. Chinook: the classic report queries (tracks per genre, invoice totals per customer, `Artist ⋈ Album ⋈ Track` with `LEFT JOIN`, `sum(Total)` per country) match Python exactly. |
| M7 ✅ | Index b-trees: `IndexSeek` for equality and ranges on indexed columns; planner picks them. | Same results as M6 with fewer pages touched (assert via a counting `Pager` middleware). Chinook: `WHERE AlbumId = 1` on `Track` uses `IFK_TrackAlbumId`; `WHERE PlaylistId = 18` on `PlaylistTrack` uses the autoindex; distinct page reads drop by an order of magnitude versus the scan on `Track` (a selective playlist on the 50-page `PlaylistTrack` gains about 3× once the schema's own 8 pages are counted; `PlaylistId = 1` matches 38% of the table and no index can beat a scan there). |
| M8 ✅ | CLI polish: REPL, output formats, error messages with positions; README. | `sqlslop test/fixtures/Chinook_Sqlite.sqlite` REPL session in the README; the whole golden suite runs in CI in under a minute on the 1 MB file (about 45 s including compilation of the tests). |

### 3.1 Reference database: Chinook (≈1 MB, real SQLite file)

The implementation is validated end-to-end against an unmodified, publicly
available SQLite database rather than only our own generated fixtures.

| | |
|---|---|
| Source | `lerocha/chinook-database`, release v1.4.5, asset `Chinook_Sqlite.sqlite` |
| URL | https://github.com/lerocha/chinook-database/releases/download/v1.4.5/Chinook_Sqlite.sqlite |
| Size | 1,067,008 bytes (1042 pages × 1024 bytes) |
| SHA-256 | `bdf635be69850bd3be09c9a2dbeef7ddfb80036bd3ef3381383cd03b61e4a61a` |
| Licence | MIT |
| Location in repo | `test/fixtures/Chinook_Sqlite.sqlite` (committed as-is; `tools/fetch_chinook.sh` re-downloads and verifies the hash) |

Verified properties (via Python `sqlite3`), which is why it is a good fit:

- `PRAGMA encoding = UTF-8`, page size 1024, file format 1/1, 199 freelist
  pages (the pager must simply skip them; nothing links to them).
- 11 tables, all ordinary rowid tables (no `WITHOUT ROWID`), 11 indexes:
  10 named `IFK_*` single-column indexes plus `sqlite_autoindex_PlaylistTrack_1`
  for the composite `PRIMARY KEY (PlaylistId, TrackId)`.
- Row counts: Album 347, Artist 275, Customer 59, Employee 8, Genre 25,
  Invoice 412, InvoiceLine 2240, MediaType 5, Playlist 18, PlaylistTrack 8715,
  Track 3503. With 1 KB pages every table but the tiny ones spans interior
  pages, so M3 is exercised for real.
- Storage classes: INTEGER, REAL (`Track.UnitPrice`, `Invoice.Total`, written by
  SQLite as binary64 — a bit-exactness test for `Bytes.float64be`), TEXT
  (dates stored as `'1962-02-18 00:00:00'`, non-ASCII names such as
  `Antônio Carlos Jobim`), and NULL (978 of 3503 `Track.Composer` values).
- DDL style stresses the parser: `[bracket]`-quoted identifiers, type names
  with parameters (`NVARCHAR(200)`, `NUMERIC(10,2)`), `NOT NULL`, table-level
  `CONSTRAINT [PK_Track] PRIMARY KEY ([TrackId])` (so rowid-alias detection
  cannot rely on inline `INTEGER PRIMARY KEY`), and `FOREIGN KEY … ON DELETE
  NO ACTION ON UPDATE NO ACTION` clauses that must be parsed and ignored.
- Largest payload is about 210 bytes, so **no overflow pages**: overflow
  (and 64 KiB pages, blobs, subnormal doubles) stays covered by the synthetic
  fixtures from `tools/mkfixtures.py`.

How it is used:

1. `tools/golden.py` runs every query in `tools/golden_queries.txt` against
   the file with Python's `sqlite3` and writes `test/golden/chinook.json`
   (query, column names, rows as JSON values; reals as their `repr`).
2. `test/TestChinook.flix` opens the file with `Pager.runWithFileRead`, runs
   each query through the full stack and compares `Vector[Vector[Value]]`
   to the decoded JSON. One failing query reports the query text and the
   first differing row.
3. The same file is the default target of `sqlslop info`, `.tables`,
   `.schema` and the README examples.

## 4. Testing strategy
- **Hermetic unit tests**: tiny databases generated by `tools/mkfixtures.py`,
  emitted as hex string constants in `test/Fixtures.flix` and decoded with
  `Util.Codec.decodeHex`; run through `Pager.runWithBytes`. No file I/O in tests.
- **Differential golden tests**: the generator also runs a list of queries in
  Python and writes expected results as JSON; Flix tests parse them with
  `Util.Json` and compare `Value` vectors. Adding a query is a one-line change.
- **Larger fixtures** (overflow, many pages) live under `test/fixtures/*.db`
  and are read with `Fs.FileRead` from the project root.
- **Real-world reference database**: `test/fixtures/Chinook_Sqlite.sqlite`
  (§3.1) with its golden suite `test/golden/chinook.json`. This is the test
  that proves we read files SQLite actually wrote, not just files our
  generator wrote; every milestone from M1 on adds queries to it.

## 5. Explicit non-goals and follow-ups
Writes and transactions, rollback journal / WAL (a `-wal` file present means
the main file may be stale; detect and warn), UTF-16 databases,
`WITHOUT ROWID` tables, subqueries and CTEs, window functions, collation
sequences other than BINARY, `GLOB`/`REGEXP`, full-text and R-tree virtual
tables, `ATTACH`, date/time functions.

## 6. Risks
- **Memory**: whole-file loading. Acceptable now; a ranged-read effect can be
  added later behind the same `Pager` interface, so nothing above changes.
- **Double decoding**: pure-Flix decoder must be bit-exact; tested against
  values written by SQLite itself (fixtures include edge cases).
- **Performance** of `Vector.slice` per page and of value boxing: measure at
  M3 with the 10k-row fixture; introduce the page cache and avoid re-slicing
  if needed.
- **SQL semantics drift**: SQLite's comparison/affinity rules are subtle. The
  differential suite is the guardrail; grow it with every bug found.
- **Fixture bias**: a generator written by us can silently share our
  misreadings of the file format. The Chinook file (§3.1) was produced by
  SQLite itself, has freelist pages, autoindexes and table-level constraints
  we did not plan for, and so catches that class of error. If a second
  real file is wanted later, the 2.1 MB Sakila SQLite port is the next
  candidate.

## 7. How the implementation departed from the plan

Decisions made while building, recorded so the plan and the code agree.

- **Errors through `Fail` everywhere, including the pager.** §2.2 had
  `runWithBytes` return a plain value and `runWithFileRead` a `Result`. Both
  handlers instead raise `Fail` (a bad header, a page out of range, an I/O
  error) and `Fail.toResult` sits at the API boundary, so the whole stack
  runs as `run { … } with Pager.withCache with Pager.runWithFileRead(path)
  with Fail.toResult`. The `Pager` effect has two operations, `header()` and
  `page(n)`; `pageSize`/`pageCount` are plain functions over the header.
- **Interior pages landed in M2, not M3.** Chinook's schema b-tree root is
  already an interior page with 1 KB pages, so `.tables` needed the DFS
  early. M3's row-count checkpoint was met at the same time.
- **Chinook facts corrected.** `sqlite_schema` has 22 rows (11 tables, 10
  `IFK_*` indexes, 1 autoindex), not 23. `PlaylistId = 1` on `PlaylistTrack`
  matches 38% of a 50-page table, so no index can beat a scan there; the M7
  proof uses a selective playlist with a 3× bound and keeps the 10× bound
  on `Track`.
- **A fourth effect, `Cursor`, holds the parser position** (peek, advance,
  last end offset, source slice), so the recursive-descent functions take
  no state. Result columns keep their source text, which is what SQLite
  uses as the column name (`COUNT(*)`, `SubStr( name , 1, 2)`).
- **Planner access paths are one enum, `Access`** (`Full`, `Rowid`,
  `IndexRange`), used both for base tables and for the right side of a
  nested-loop join, so a join condition on an indexed column seeks per left
  row. `WHERE` conjuncts are pushed to the earliest table that can evaluate
  them (never into a `LEFT JOIN`'s `ON`). An `explain` command renders the
  choice.
- **Aggregates follow SQLite's observable rules**, verified against Python
  before coding: bare columns come from a group's first row unless exactly
  one `min`/`max` is present, groups emerge in key order, `sum()` of
  integers errors on overflow, `total()` of nothing is `0.0`.
- **Two file-format details not in the plan:** SQLite stores an integral
  REAL (`4.0`) as an integer in the record and converts it back on read for
  REAL-affinity columns; and Flix's `==`/`Order` on `Float64` distinguish
  `-0.0` from `0.0`, which SQLite does not, so comparisons use IEEE
  operators and `-0.0` renders as `0.0`.
- **Only BINARY-collated, non-partial, ascending indexes are used for
  seeks.** Collations are parsed and recorded on columns and index columns;
  anything else falls back to a scan. Automatic indexes derive their
  columns from the declared `PRIMARY KEY`.
- **Fixtures guard against my own arithmetic.** Varint and IEEE 754 test
  vectors are emitted by `tools/mkfixtures.py` from SQLite's documented
  algorithms, after hand-written 9-byte varint expectations turned out
  wrong while the decoder was right. The same pattern repeated throughout:
  when a test disagreed with the engine, Python's `sqlite3` settled it.
- **Flix keywords met along the way:** `run`, `select`, `query`, `from`,
  `alias`, `as`, `where` cannot name functions, locals or record fields;
  `match` guards must be pure; local `def`s are not generalised, so a
  `Void`-returning helper must be module-level.

## 8. Follow-ups

In rough order of value: subqueries in `FROM` and `IN`; a warning when a
`-wal` file sits next to the database; `WITHOUT ROWID` tables (index-only
b-trees are already readable); a `LIKE 'prefix%'` range on indexed text
columns; `GLOB`; date/time functions; UTF-16 text (needs a decoder, since
the standard library only reads UTF-8).

## 9. Phase 2: SQL coverage, still read-only

Eight more milestones in dependency order. Each keeps the rules of phase 1:
`check` and `test` green, every feature proven by golden queries that
Python's `sqlite3` (3.40) answers on the Chinook file, pure Flix, no writes.
Where Chinook lacks a feature (`WITHOUT ROWID`, a text index), the fixture
generator provides it. The engine's architecture stays: parser → binder →
`Plan` enum → push-based `Exec` over `Emit[Row]`.

| # | Deliverable | Proof |
|---|---|---|
| M9 ✅ | **Derived tables, views, `USING`/`NATURAL`.** `FROM (SELECT …) [AS a]` plans the inner query and exposes its result columns as a table scope; `CREATE VIEW` entries in `sqlite_schema` parse and a view name in `FROM` inlines its `SELECT`; `JOIN … USING (c, …)` and `NATURAL JOIN` rewrite to `ON` with the shared columns projected once. | Golden: `SELECT artist, n FROM (SELECT ar.Name AS artist, COUNT(*) AS n FROM Artist ar JOIN Album al USING (ArtistId) GROUP BY ar.ArtistId) WHERE n > 10 ORDER BY n DESC, artist`; a view fixture generated with `CREATE VIEW` (Chinook has none) answered through the view; `explain` shows the derived table as a nested plan. |
| M10 ✅ | **Subqueries in expressions.** `IN (SELECT …)`, `NOT IN`, `EXISTS`/`NOT EXISTS`, scalar subqueries (`= (SELECT …)`, in result columns), first uncorrelated (evaluated once, cached), then correlated (outer slots visible inside; re-evaluated per outer row, with the inner plan's access paths keyed on the outer values exactly as joins are). Three-valued `IN` with NULLs in the subquery result. | Golden: `WHERE AlbumId IN (SELECT AlbumId FROM Album WHERE ArtistId = 1)`; `WHERE NOT EXISTS (SELECT 1 FROM Invoice i WHERE i.CustomerId = c.CustomerId)`; `SELECT Name, (SELECT COUNT(*) FROM Track t WHERE t.AlbumId = al.AlbumId) AS n FROM Album al`; `WHERE Total = (SELECT MAX(Total) FROM Invoice)`; the NULL case `WHERE x NOT IN (SELECT nullable_col …)` returning no rows. Page counts: the correlated count-per-album query seeks `IFK_TrackAlbumId` per outer row. |
| M11 ✅ | **Compound `SELECT` and the remaining join kinds.** `UNION`, `UNION ALL`, `INTERSECT`, `EXCEPT` (left-associative, `ORDER BY`/`LIMIT` applying to the whole compound, column count checked); `VALUES (…), (…)` as a table; `RIGHT JOIN` and `FULL OUTER JOIN` (SQLite 3.39+). | Golden: customers and employees in one list with `UNION`; `EXCEPT` of artists with and without albums; `INTERSECT` of genres on two playlists; `FULL JOIN` of `Playlist` and a filtered `PlaylistTrack`; `SELECT * FROM (VALUES (1,'a'),(2,'b'))`. |
| M12 ✅ | **Common table expressions.** `WITH name [(cols)] AS (SELECT …), … SELECT …` as named derived tables, then `WITH RECURSIVE` (initial `SELECT` `UNION [ALL]` recursive step, evaluated as a queue until no new rows; `LIMIT` on the recursive query honoured as a safety stop). | Golden: the classic `Employee.ReportsTo` hierarchy with depth and path (`GROUP_CONCAT` of names); a numbers CTE `1..100` summed; a CTE referenced twice in the main query. A cycle guard test: a recursive query without a stop condition fails with a clear error after a configurable row limit instead of hanging. |
| M13 ✅ | **Expressions, functions and collations.** `GLOB`; `COLLATE NOCASE`/`RTRIM`/`BINARY` on expressions and `ORDER BY`, and NOCASE indexes becoming usable for seeks; `ORDER BY … NULLS FIRST/LAST`; `IS [NOT] DISTINCT FROM`; `IIF`, `SIGN`, `PRINTF`/`FORMAT` (the `%d %s %f %x %%` subset), `UNICODE`/`CHAR`, `INSTR` on blobs, `RANDOM` excluded (not golden-able); the date/time functions `DATE`, `TIME`, `DATETIME`, `JULIANDAY`, `STRFTIME`, `UNIXEPOCH` with the common modifiers (`start of month`, `+N days`, `weekday N`, `localtime` excluded). Chinook stores dates as text, so these unlock its reports. | Golden: revenue per year `STRFTIME('%Y', InvoiceDate)`; invoices in the last quarter of 2012 via `DATE(InvoiceDate, 'start of month', '-2 months')`; `ORDER BY Composer NULLS LAST`; `WHERE Name GLOB 'A*[0-9]'`; `PRINTF('%05.2f', UnitPrice)`; `WHERE Name = 'ac/dc' COLLATE NOCASE` using the index on a generated NOCASE fixture. |
| M14 ✅ | **Window functions.** `OVER (PARTITION BY … ORDER BY …)` with `ROW_NUMBER`, `RANK`, `DENSE_RANK`, `NTILE`, `LAG`/`LEAD`, `FIRST_VALUE`/`LAST_VALUE`, and the aggregates `SUM`/`COUNT`/`AVG`/`MIN`/`MAX` as windows; the default frame (`RANGE BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW`) plus explicit `ROWS BETWEEN n PRECEDING AND m FOLLOWING`; named windows (`WINDOW w AS (…)`). A new `Window` operator after `Sort`, evaluating per partition. | Golden: top 3 tracks per genre by `Milliseconds` with `ROW_NUMBER() OVER (PARTITION BY GenreId ORDER BY Milliseconds DESC)`; running total of invoice `Total` per customer; `LAG(InvoiceDate) OVER (PARTITION BY CustomerId ORDER BY InvoiceDate)` gaps; a 3-row moving average over `Track.Bytes`. |
| M15 ✅ | **`WITHOUT ROWID` tables and index-driven access.** Tables whose rows live in an index b-tree keyed by the primary key (`forEachIndexEntry` already walks them): binding where the key columns play the rowid's role, seeks by key prefix; covering indexes (skip the rowid seek when the index holds every needed column, reported as `USING COVERING INDEX`); `ORDER BY` satisfied by an index's order (drop the `Sort`); `LIKE 'prefix%'` as a text range. | Generator fixture with a `WITHOUT ROWID` table and a composite text key, round-tripped and seeked; Chinook: `SELECT AlbumId FROM Track WHERE AlbumId = 1` reads no `Track` pages; `SELECT TrackId FROM PlaylistTrack WHERE PlaylistId = 1 ORDER BY TrackId` plans no `Sort`; page counts asserted through the counting pager. |
| M16 | **Performance and a second real file**, so the growing golden suite stays under a minute. Hash joins for unkeyed equality joins; `LIMIT` early termination through a `Stop` effect honoured by the scans; join reordering by access-path selectivity; the Sakila SQLite port (2.1 MB, written by SQLite, with views, overflow pages and more indexes) added as a second golden target with its own query list. | The full suite (both files, all golden queries) under 60 s in CI; `Album, Track WHERE t.AlbumId = a.AlbumId` without an index plans a hash join and reads each table once; `SELECT * FROM Track LIMIT 1` reads under 5 pages; every Sakila golden query matches Python. |

### 9.1 Order and dependencies

M9 (derived tables) is the foundation: M10's subqueries, M11's compounds and
M12's CTEs are all "a `SELECT` used where a table or a value is expected",
and share its machinery for planning a nested query and reading its rows.
M12's recursion needs M11's `UNION ALL`. M13 and M14 are independent of each
other and of M15; M13 should precede M14 only because window frames reuse the
collation-aware comparison. M15 is the one milestone that touches the file
format again. M16 can start any time after M10 and is the natural companion
to the suite growing past a hundred and fifty queries.

### 9.2 What stays out

Writes of any kind, `ATTACH`, virtual tables (FTS, R-tree, JSON1's table
functions), `PRAGMA` beyond what `info` already shows, user-defined
functions, and `localtime` date modifiers (time zones). Each is either a
write path, an extension, or environment-dependent and so not golden-able.
