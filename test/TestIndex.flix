// Index b-trees: traversal with bounds, planner choices, and the page
// reads they save.
use SqlSlop.BTree
use SqlSlop.Exec
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.Plan
use SqlSlop.Schema
use SqlSlop.SqlError.SqlError
use SqlSlop.Sql.Parser
use SqlSlop.Value.Value

def ixi(x: Int64): Value = Value.Integer(x)

def cmpPrefix(entry: Vector[Value], key: List[Value]): Comparison =
    def loop(i, rest) = match rest {
        case Nil => Comparison.EqualTo
        case k :: more => match SqlSlop.Eval.compare(Vector.get(i, entry), k) {
            case Comparison.EqualTo => loop(i + 1, more)
            case c => c
        }
    };
    loop(0, key)

def entries(root: Int32, lower: Option[(List[Value], Bool)], upper: Option[(List[Value], Bool)]): List[Vector[Value]] \ {Pager, Fail} = region rc {
    let buf = MutList.empty(rc);
    BTree.forEachIndexEntry(root, lower, upper, cmpPrefix, e -> MutList.push(e, buf));
    MutList.toList(buf)
}

def explainChinook(sql: String): Result[SqlError, String] \ Fs.FileRead =
    run {
        Plan.explain(Plan.plan(Parser.parseSelect(sql), Schema.load()))
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult

///
/// Rows and distinct pages read (the cache sits inside the counter, so
/// re-reads of the same page are free, as in the CLI).
///
def chinookReads(sql: String): Result[SqlError, (Int32, Int32)] \ Fs.FileRead =
    run {
        let ((_, rows), reads) = Pager.withCounting(() -> Pager.withCache(() -> Exec.runSql(sql)));
        (List.length(rows), reads)
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult

@Test
def indexFullTraversalIsSortedAndComplete(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        let all = entries(428, None, None);   // IFK_TrackAlbumId
        let keys = List.map(e -> Vector.get(0, e), all);
        let sorted = List.zip(keys, List.drop(1, keys)) |> List.forAll(p -> SqlSlop.Eval.compare(fst(p), snd(p)) != Comparison.GreaterThan);
        let rowids = List.map(e -> Vector.get(1, e), all) |> List.sort;
        (List.length(all), sorted, List.head(rowids), List.last(rowids), Vector.length(Option.getWithDefault(Vector#{}, List.head(all))))
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult;
    Assert.assertEq(expected = Ok((3503, true, Some(ixi(1i64)), Some(ixi(3503i64)), 2)), result)

@Test
def indexBoundedTraversal(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        let eq1 = entries(428, Some((ixi(1i64) :: Nil, true)), Some((ixi(1i64) :: Nil, true)));
        let range = entries(428, Some((ixi(300i64) :: Nil, false)), Some((ixi(305i64) :: Nil, false)));
        let open = entries(428, Some((ixi(345i64) :: Nil, true)), None);
        let playlist1 = entries(406, Some((ixi(1i64) :: Nil, true)), Some((ixi(1i64) :: Nil, true)));   // autoindex (PlaylistId, TrackId)
        let composite = entries(406, Some((ixi(1i64) :: ixi(3400i64) :: Nil, false)), Some((ixi(1i64) :: Nil, true)));
        let none = entries(428, Some((ixi(9999i64) :: Nil, true)), Some((ixi(9999i64) :: Nil, true)));
        (List.length(eq1), List.forAll(e -> Vector.get(0, e) == ixi(1i64), eq1),
         List.length(range), List.length(open), List.length(playlist1), List.length(composite), List.length(none))
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult;
    // counts verified with Python's sqlite3
    Assert.assertEq(expected = Ok((10, true, 4, 3, 3290, 101, 0)), result)

@Test
def indexPlannerChoices(): Unit \ {Assert, Fs.FileRead} =
    let first = s -> Result.map(text -> Option.getWithDefault("", List.head(String.lines(String.trim(text)))), explainChinook(s));
    Assert.assertEq(expected = Ok("SEARCH Track USING INDEX IFK_TrackAlbumId (AlbumId=?)"), first("SELECT * FROM Track WHERE AlbumId = 1"));
    // PlaylistTrack's columns are exactly the autoindex's, so even * is covered
    Assert.assertEq(expected = Ok("SEARCH PlaylistTrack USING COVERING INDEX sqlite_autoindex_PlaylistTrack_1 (PlaylistId=?)"), first("SELECT * FROM PlaylistTrack WHERE PlaylistId = 1"));
    Assert.assertEq(expected = Ok("SEARCH PlaylistTrack USING COVERING INDEX sqlite_autoindex_PlaylistTrack_1 (PlaylistId=? AND TrackId>?)"), first("SELECT * FROM PlaylistTrack WHERE PlaylistId = 1 AND TrackId > 3400"));
    Assert.assertEq(expected = Ok("SEARCH Track USING INDEX IFK_TrackAlbumId (AlbumId>? AND AlbumId<?)"), first("SELECT * FROM Track WHERE AlbumId > 300 AND AlbumId < 305"));
    Assert.assertEq(expected = Ok("SEARCH Track USING INDEX IFK_TrackAlbumId (AlbumId>=? AND AlbumId<=?)"), first("SELECT * FROM Track WHERE AlbumId BETWEEN 1 AND 2"));
    Assert.assertEq(expected = Ok("SEARCH Track USING INTEGER PRIMARY KEY (rowid=?)"), first("SELECT * FROM Track WHERE TrackId = 5 AND AlbumId = 1"));
    Assert.assertEq(expected = Ok("SCAN Track"), first("SELECT * FROM Track WHERE AlbumId = 1 OR AlbumId = 2"));
    Assert.assertEq(expected = Ok("SCAN Track"), first("SELECT * FROM Track WHERE AlbumId + 0 = 1"));
    Assert.assertEq(expected = Ok("SCAN Track"), first("SELECT * FROM Track WHERE Name = 'x'"));
    // joins: the right side is reached through its index on the join column
    match explainChinook("SELECT * FROM Album al JOIN Track t ON t.AlbumId = al.AlbumId WHERE al.AlbumId > 340") {
        case Ok(text) =>
            Assert.assertTrue(String.contains(substr = "INNER JOIN SEARCH Track USING INDEX IFK_TrackAlbumId (AlbumId=?)", text));
            Assert.assertTrue(String.contains(substr = "SCAN Album", text))
        case Err(e) => Assert.fail(SqlError.message(e))
    };
    match explainChinook("SELECT * FROM Artist ar LEFT JOIN Album al ON al.ArtistId = ar.ArtistId") {
        case Ok(text) => Assert.assertTrue(String.contains(substr = "LEFT JOIN SEARCH Album USING INDEX IFK_AlbumArtistId (ArtistId=?)", text))
        case Err(e) => Assert.fail(SqlError.message(e))
    }

///
/// The M7 proof: the same rows with far fewer distinct pages read. Each
/// pair runs the query through its index and then with the key hidden
/// behind `+ 0`, which forces a scan. Every run also pays about 8 pages
/// to load the schema, which bounds the ratio on small tables such as
/// PlaylistTrack (about 50 pages).
///
@Test
def indexSeeksReadFewerPages(): Unit \ {Assert, Fs.FileRead} =
    let pair = (seekSql, scanSql, factor) -> match (chinookReads(seekSql), chinookReads(scanSql)) {
        case (Ok((n1, seek)), Ok((n2, scan))) => (n1 == n2, seek * factor < scan, "${n1} rows: seek ${seek} pages, scan ${scan}, want ${factor}x")
        case (a, b) => (false, false, "${a} ${b}")
    };
    let results =
        pair("SELECT * FROM Track WHERE AlbumId = 1", "SELECT * FROM Track WHERE AlbumId + 0 = 1", 10) ::
        pair("SELECT * FROM PlaylistTrack WHERE PlaylistId = 18", "SELECT * FROM PlaylistTrack WHERE PlaylistId + 0 = 18", 3) ::
        pair("SELECT t.TrackId FROM Album al JOIN Track t ON t.AlbumId = al.AlbumId WHERE al.AlbumId = 5",
             "SELECT t.TrackId FROM Album al JOIN Track t ON t.AlbumId + 0 = al.AlbumId WHERE al.AlbumId = 5", 5) :: Nil;
    let report = List.map(r -> { let (_, _, m) = r; m }, results) |> String.intercalate("; ");
    Assert.assertTrueWithMsg(List.forAll(r -> { let (same, _, _) = r; same }, results), "row counts differ: ${report}");
    Assert.assertTrueWithMsg(List.forAll(r -> { let (_, fewer, _) = r; fewer }, results), report)

@Test
def indexCollationGuard(): Unit \ Assert =
    // both indexes are usable, but b_v_nocase (COLLATE NOCASE) does not serve a BINARY comparison
    let result = run {
        let entries = Schema.load();
        let usable = Schema.usableIndexes("b", entries) |> List.map(i -> i#name);
        let plan1 = Plan.explain(Plan.plan(Parser.parseSelect("SELECT * FROM b WHERE a_id = 1"), entries));
        let plan2 = Plan.explain(Plan.plan(Parser.parseSelect("SELECT * FROM b WHERE v = 1.5"), entries));
        let rows = snd(Exec.runSql("SELECT id FROM b WHERE a_id = 1 ORDER BY id"));
        let joined = snd(Exec.runSql("SELECT a.name, b.id FROM a JOIN b ON b.a_id = a.id ORDER BY b.id"));
        (usable, String.trim(plan1), String.trim(plan2), rows, joined)
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult;
    Assert.assertEq(expected = Ok(("b_a_id" :: "b_v_nocase" :: Nil,
        "SEARCH b USING INDEX b_a_id (a_id=?)\n  FILTER\nPROJECT 3 columns",
        "SCAN b\n  FILTER\nPROJECT 3 columns",
        Vector#{ixi(10i64)} :: Vector#{ixi(11i64)} :: Nil,
        Vector#{Value.Text("one"), ixi(10i64)} :: Vector#{Value.Text("one"), ixi(11i64)} :: Vector#{Value.Text("two"), ixi(12i64)} :: Nil)), result)
