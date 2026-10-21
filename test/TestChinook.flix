//
// Checks against the unmodified Chinook database (PLAN.md §3.1), a file
// written by SQLite itself rather than by our fixture generator.
//
use SqlSlop.Bytes
use SqlSlop.Fail
use SqlSlop.Header
use SqlSlop.Pager
use SqlSlop.SqlError.SqlError

pub def chinookPath(): String = "test/fixtures/Chinook_Sqlite.sqlite"

@Test
def chinookHeader(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        Pager.header()
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult;
    match result {
        case Err(e) => Assert.fail(SqlError.message(e))
        case Ok(h)  =>
            Assert.assertEq(expected = 1024, h#pageSize);
            Assert.assertEq(expected = 0, h#reservedBytes);
            Assert.assertEq(expected = 1042, h#pageCount);
            Assert.assertEq(expected = 1042, h#pageCountInHeader);
            Assert.assertEq(expected = 199, h#freelistCount);
            Assert.assertTrue(h#firstFreelistTrunk > 0);
            Assert.assertEq(expected = "UTF-8", Header.encodingName(h#textEncoding));
            Assert.assertEq(expected = 1, h#writeVersion);
            Assert.assertEq(expected = 1, h#readVersion);
            Assert.assertEq(expected = 4, h#schemaFormat);
            Assert.assertEq(expected = 0, h#userVersion);
            Assert.assertEq(expected = 0, h#largestRootPage);
            Assert.assertEq(expected = h#changeCounter, h#versionValidFor)
    }

@Test
def chinookEveryPageIsReadable(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        let count = Pager.pageCount();
        let total = Vector.range(1, count + 1)
            |> Vector.map(n -> Vector.length(Pager.page(n)))
            |> Vector.sum;
        (count, total, Bytes.u8(0, Pager.page(2)))
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult;
    // 1042 pages of 1024 bytes; page 2 is a b-tree page (type byte 0x02/0x05/0x0a/0x0d) or a freelist page.
    match result {
        case Err(e)              => Assert.fail(SqlError.message(e))
        case Ok((count, total, _)) =>
            Assert.assertEq(expected = 1042, count);
            Assert.assertEq(expected = 1067008, total)
    }

@Test
def chinookPage1IsTableLeafOrInterior(): Unit \ {Assert, Fs.FileRead} =
    // The schema b-tree root is page 1; its page header starts at offset 100.
    let result = run {
        Bytes.u8(100, Pager.page(1))
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult;
    match result {
        case Ok(t)  => Assert.assertTrue(t == 0x0d or t == 0x05)
        case Err(e) => Assert.fail(SqlError.message(e))
    }

@Test
def chinookSchemaPage1IsInterior(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        let h = SqlSlop.BTree.parsePageHeader(1, Pager.page(1));
        (h#pageType, h#cellCount, h#rightmostChild)
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult;
    Assert.assertEq(expected = Ok((SqlSlop.BTree.PageType.TableInterior, 7, 419)), result)

///
/// 22 entries: 11 tables, 10 named `IFK_*` indexes and one autoindex whose
/// `sql` is NULL.
///
@Test
def chinookSchemaListing(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        SqlSlop.Schema.load()
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult;
    match result {
        case Err(e) => Assert.fail(SqlError.message(e))
        case Ok(entries) =>
            Assert.assertEq(expected = 22, List.length(entries));
            let tables = SqlSlop.Schema.tables(entries) |> List.map(e -> e#name) |> List.sort;
            Assert.assertEq(expected =
                "Album" :: "Artist" :: "Customer" :: "Employee" :: "Genre" :: "Invoice" :: "InvoiceLine" ::
                "MediaType" :: "Playlist" :: "PlaylistTrack" :: "Track" :: Nil, tables);
            let indexes = SqlSlop.Schema.indexes(entries);
            Assert.assertEq(expected = 11, List.length(indexes));
            Assert.assertEq(expected = 10, List.length(List.filter(e -> String.startsWith(prefix = "IFK_", e#name), indexes)));
            match List.find(e -> e#name == "sqlite_autoindex_PlaylistTrack_1", indexes) {
                case None    => Assert.fail("autoindex missing")
                case Some(a) =>
                    Assert.assertEq(expected = "PlaylistTrack", a#tblName);
                    Assert.assertEq(expected = 406, a#rootPage);
                    Assert.assertEq(expected = None, a#sql)
            };
            match SqlSlop.Schema.findTable("track", entries) {
                case None    => Assert.fail("Track missing")
                case Some(t) =>
                    Assert.assertEq(expected = 409, t#rootPage);
                    Assert.assertTrue(Option.exists(s -> String.startsWith(prefix = "CREATE TABLE [Track]", s), t#sql))
            }
    }

///
/// Full scans through interior pages return the documented row counts.
///
@Test
def chinookTableRowCounts(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        let entries = SqlSlop.Schema.load();
        let count = name -> match SqlSlop.Schema.findTable(name, entries) {
            case Some(t) => SqlSlop.Emit.count(() -> SqlSlop.BTree.tableScan(t#rootPage))
            case None    => -1
        };
        (count("Album"), count("Artist"), count("Customer"), count("Employee"), count("Genre"), count("Invoice"),
         count("InvoiceLine"), count("MediaType"), count("Playlist"), count("PlaylistTrack"), count("Track"))
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult;
    Assert.assertEq(expected = Ok((347, 275, 59, 8, 25, 412, 2240, 5, 18, 8715, 3503)), result)

///
/// Rows decode into the expected storage classes: Track 3503's record has
/// a REAL unit price and the schema's rowid-alias column is NULL.
///
@Test
def chinookTrackRecords(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        let rows = SqlSlop.Emit.collect(() -> SqlSlop.BTree.tableScan(409));
        let decoded = List.map(row -> { let (rowid, payload) = row; (rowid, SqlSlop.Record.decode(payload)) }, rows);
        let nullComposers = List.length(List.filter(r -> Vector.get(5, snd(r)) == SqlSlop.Value.Value.Null, decoded));
        let last = List.last(decoded);
        (nullComposers, Option.map(fst, last), Option.map(r -> Vector.get(0, snd(r)), last),
         Option.map(r -> Vector.get(8, snd(r)), last), Option.map(r -> Vector.length(snd(r)), last))
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult;
    Assert.assertEq(expected = Ok((978, Some(3503i64), Some(SqlSlop.Value.Value.Null),
        Some(SqlSlop.Value.Value.Real(0.99f64)), Some(9))), result)

///
/// Seeking Track rowid 3503 reads at most 3 pages (the tree has 2 levels).
///
@Test
def chinookSeekTrack3503(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        let (payload, reads) = Pager.withCounting(() -> SqlSlop.BTree.tableSeek(409, 3503i64));
        let name = Option.map(p -> Vector.get(1, SqlSlop.Record.decode(p)), payload);
        let first = Option.map(p -> Vector.get(1, SqlSlop.Record.decode(p)), SqlSlop.BTree.tableSeek(409, 1i64));
        (name, reads, first, SqlSlop.BTree.tableSeek(409, 3504i64), SqlSlop.BTree.tableSeek(409, 0i64))
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult;
    match result {
        case Err(e) => Assert.fail(SqlError.message(e))
        case Ok((name, reads, first, past, before)) =>
            Assert.assertEq(expected = Some(SqlSlop.Value.Value.Text("Koyaanisqatsi")), name);
            Assert.assertTrue(reads <= 3);
            Assert.assertEq(expected = Some(SqlSlop.Value.Value.Text("For Those About To Rock (We Salute You)")), first);
            Assert.assertEq(expected = (None, None), (past, before))
    }

///
/// Every CREATE statement in the file parses, and every table's first
/// column is recognised as the rowid alias through its table-level
/// `CONSTRAINT ... PRIMARY KEY` clause, except the composite-key
/// PlaylistTrack.
///
@Test
def chinookSchemaBinding(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        let entries = SqlSlop.Schema.load();
        let tables = List.map(SqlSlop.Schema.tableInfo, SqlSlop.Schema.tables(entries));
        let indexes = List.map(e -> SqlSlop.Schema.indexInfo(e, entries), SqlSlop.Schema.indexes(entries));
        (tables, indexes)
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult;
    match result {
        case Err(e) => Assert.fail(SqlError.message(e))
        case Ok((tables, indexes)) =>
            Assert.assertEq(expected = 11, List.length(tables));
            List.forEach(t -> {
                let expected = if (t#name == "PlaylistTrack") None else Some(0);
                Assert.assertEqWithMsg(expected = expected, t#rowidAlias, "rowid alias of ${t#name}")
            }, tables);
            match List.find(t -> t#name == "Track", tables) {
                case None => Assert.fail("Track missing")
                case Some(track) =>
                    Assert.assertEq(expected = Vector#{"TrackId", "Name", "AlbumId", "MediaTypeId", "GenreId", "Composer", "Milliseconds", "Bytes", "UnitPrice"},
                        Vector.map(c -> c#name, track#columns));
                    Assert.assertEq(expected = Some("NUMERIC(10,2)"), (Vector.get(8, track#columns))#declaredType);
                    Assert.assertEq(expected = SqlSlop.Schema.Affinity.NumericAffinity, (Vector.get(8, track#columns))#affinity);
                    Assert.assertEq(expected = SqlSlop.Schema.Affinity.TextAffinity, (Vector.get(1, track#columns))#affinity);
                    Assert.assertEq(expected = SqlSlop.Schema.Affinity.IntegerAffinity, (Vector.get(6, track#columns))#affinity);
                    Assert.assertTrue((Vector.get(1, track#columns))#notNull);
                    Assert.assertFalse((Vector.get(5, track#columns))#notNull)
            };
            Assert.assertEq(expected = 11, List.length(indexes));
            Assert.assertEq(expected = 0, List.length(List.filter(Option.isEmpty, indexes)));
            match List.find(i -> i#name == "sqlite_autoindex_PlaylistTrack_1", List.flatMap(Option.toList, indexes)) {
                case None => Assert.fail("autoindex not derived")
                case Some(a) =>
                    Assert.assertEq(expected = Vector#{("PlaylistId", true), ("TrackId", true)}, a#columns);
                    Assert.assertTrue(a#unique);
                    Assert.assertTrue(a#binary)
            };
            match List.find(i -> i#name == "IFK_TrackAlbumId", List.flatMap(Option.toList, indexes)) {
                case None => Assert.fail("IFK_TrackAlbumId missing")
                case Some(i) =>
                    Assert.assertEq(expected = "Track", i#table);
                    Assert.assertEq(expected = 428, i#rootPage);
                    Assert.assertEq(expected = Vector#{("AlbumId", true)}, i#columns);
                    Assert.assertFalse(i#unique);
                    Assert.assertFalse(i#partial)
            }
    }
