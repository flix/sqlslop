// The multi-page file fixture: 10 000 rows through interior pages and a
// 100 kB blob through a long overflow chain.
use SqlSlop.BTree
use SqlSlop.Emit
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.Record
use SqlSlop.Schema
use SqlSlop.SqlError.SqlError
use SqlSlop.Value.Value

def rootOf(name: String): Int32 \ {Pager, Fail} = match Schema.findTable(name, Schema.load()) {
    case Some(t) => t#rootPage
    case None    => Fail.corrupt("fixture has no table ${name}")
}

@Test
def largeScanAllRows(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        let rows = Emit.collect(() -> BTree.tableScan(rootOf("big")));
        let rowids = List.map(fst, rows);
        let ascending = List.zip(rowids, List.drop(1, rowids)) |> List.forAll(p -> fst(p) < snd(p));
        let lastRow = Option.map(r -> Record.decode(snd(r)), List.last(rows));
        (List.length(rows), List.head(rowids), List.last(rowids), ascending, lastRow)
    } with Pager.runWithFileRead(Fixtures.largePath())
      with Fail.toResult;
    let n = Fixtures.largeRowCount();
    Assert.assertEq(expected = Ok((n, Some(1i64), Some(Int32.toInt64(n)), true,
        Some(Vector#{Value.Null, Value.Integer(Int32.toInt64(n) * Int32.toInt64(n)), Value.Text("row-${n}")}))), result)

@Test
def largeSeekHitsAndMisses(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        let root = rootOf("big");
        let get = id -> Option.map(Record.decode, BTree.tableSeek(root, id));
        (get(5000i64), get(1i64), get(0i64), get(10001i64), get(-5i64))
    } with Pager.runWithFileRead(Fixtures.largePath())
      with Fail.toResult;
    Assert.assertEq(expected = Ok((
        Some(Vector#{Value.Null, Value.Integer(25000000i64), Value.Text("row-5000")}),
        Some(Vector#{Value.Null, Value.Integer(1i64), Value.Text("row-1")}),
        None, None, None)), result)

///
/// A seek descends one path of the tree, so it reads one page per level.
/// The fixture's `big` tree has two levels: root plus one leaf.
///
@Test
def largeSeekReadsFewPages(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        let root = rootOf("big");
        let (hit, reads) = Pager.withCounting(() -> Option.isEmpty(BTree.tableSeek(root, 7777i64)));
        let (_, scanReads) = Pager.withCounting(() -> Emit.count(() -> BTree.tableScan(root)));
        (hit, reads, scanReads)
    } with Pager.runWithFileRead(Fixtures.largePath())
      with Fail.toResult;
    match result {
        case Err(e) => Assert.fail(SqlError.message(e))
        case Ok((missing, reads, scanReads)) =>
            Assert.assertFalse(missing);
            Assert.assertTrue(reads <= 3);
            Assert.assertTrue(scanReads > 20)
    }

@Test
def largeBlobRoundTrips(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        Option.map(Record.decode, BTree.tableSeek(rootOf("blobs"), 1i64))
    } with Pager.runWithFileRead(Fixtures.largePath())
      with Fail.toResult;
    Assert.assertEq(expected = Ok(Some(Vector#{Value.Null, Value.Blob(Fixtures.largePattern(Fixtures.largeBlobLength()))})), result)

@Test
def largeCacheDoesNotChangeResults(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        let root = rootOf("big");
        let plain = Emit.count(() -> BTree.tableScan(root));
        let (cached, reads) = Pager.withCounting(() -> Pager.withCache(() -> {
            let a = Emit.count(() -> BTree.tableScan(root));
            let b = Emit.count(() -> BTree.tableScan(root));
            a + b
        }));
        let (_, uncachedReads) = Pager.withCounting(() -> Emit.count(() -> BTree.tableScan(root)));
        (plain, cached, reads, uncachedReads)
    } with Pager.runWithFileRead(Fixtures.largePath())
      with Fail.toResult;
    match result {
        case Err(e) => Assert.fail(SqlError.message(e))
        case Ok((plain, cached, reads, uncachedReads)) =>
            Assert.assertEq(expected = Fixtures.largeRowCount(), plain);
            Assert.assertEq(expected = 2 * plain, cached);
            // Two scans through the cache cost the same page reads as one scan without it.
            Assert.assertEq(expected = uncachedReads, reads)
    }
