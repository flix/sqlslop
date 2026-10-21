use SqlSlop.BTree
use SqlSlop.BTree.PageType
use SqlSlop.Emit
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.SqlError.SqlError

@Test
def btreeTinyPageHeaders(): Unit \ Assert =
    let result = run {
        let h1 = BTree.parsePageHeader(1, Pager.page(1));
        let h2 = BTree.parsePageHeader(2, Pager.page(2));
        (h1#pageType, h1#headerOffset, h1#cellCount, h2#pageType, h2#headerOffset, h2#headerSize, h2#cellCount, h2#rightmostChild)
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    Assert.assertEq(expected = Ok((PageType.TableLeaf, 100, 1, PageType.TableLeaf, 0, 8, 5, 0)), result)

@Test
def btreeTinyScanRowidsInOrder(): Unit \ Assert =
    let result = run {
        Emit.collect(() -> BTree.tableScan(2)) |> List.map(fst)
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    Assert.assertEq(expected = Ok(-7i64 :: 1i64 :: 2i64 :: 3i64 :: 1000000i64 :: Nil), result)

@Test
def btreeCellOffsetsAreChecked(): Unit \ Assert =
    let result = run {
        let page = Pager.page(2);
        let hdr = BTree.parsePageHeader(2, page);
        BTree.cellOffset(hdr, 5, page)
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    Assert.assertTrue(Result.isErr(result))

@Test
def btreeRejectsUnknownPageType(): Unit \ Assert =
    let result = run {
        BTree.parsePageHeader(2, Vector.map(_ -> 0i8, Pager.page(2)))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    match result {
        case Err(SqlError.Corrupt(msg)) => Assert.assertTrue(String.contains(substr = "page type", msg))
        case Ok(_)                      => Assert.fail("expected Corrupt")
        case Err(e)                     => Assert.fail(SqlError.message(e))
    }

@Test
def btreeLocalPayloadSize(): Unit \ Assert =
    // U = 512: X = 477, M = 39, K = M + (P - M) mod 508.
    Assert.assertEq(expected = 477, BTree.localPayloadSize(512, 477));
    Assert.assertEq(expected = 39, BTree.localPayloadSize(512, 478));   // K = 478 > X
    Assert.assertEq(expected = 39, BTree.localPayloadSize(512, 547));   // K = M
    Assert.assertEq(expected = 52, BTree.localPayloadSize(512, 560));   // K = 52 <= X
    Assert.assertEq(expected = 39, BTree.localPayloadSize(512, 1504));  // K = 39 + 957 mod 508 = 488 > X
    // U = 1024: X = 989, M = 32384/255 - 23 = 103.
    Assert.assertEq(expected = 989, BTree.localPayloadSize(1024, 989));
    Assert.assertEq(expected = 103, BTree.localPayloadSize(1024, 990))

///
/// Every row of the `overflow` fixture round-trips, including those whose
/// local part is exactly `M` and those that span several overflow pages.
///
@Test
def btreeOverflowRowsRoundTrip(): Unit \ Assert =
    let result = run {
        Emit.collect(() -> BTree.tableScan(2))
            |> List.map(row -> SqlSlop.Record.decode(snd(row)))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.overflow()))
      with Fail.toResult;
    let expected = List.map(n -> Vector#{SqlSlop.Value.Value.Null, SqlSlop.Value.Value.Text(Fixtures.overflowText(n))}, Fixtures.overflowLengths());
    Assert.assertEq(expected = Ok(expected), result)

@Test
def btreeOverflowSeek(): Unit \ Assert =
    let lengths = List.toVector(Fixtures.overflowLengths());
    let lastId = Vector.length(lengths);
    let result = run {
        let payload = BTree.tableSeek(2, Int32.toInt64(lastId));
        (Option.map(p -> SqlSlop.Record.decode(p), payload), BTree.tableSeek(2, Int32.toInt64(lastId + 1)))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.overflow()))
      with Fail.toResult;
    let text = Fixtures.overflowText(Vector.get(lastId - 1, lengths));
    Assert.assertEq(expected = Ok((Some(Vector#{SqlSlop.Value.Value.Null, SqlSlop.Value.Value.Text(text)}), None)), result)

@Test
def btreeTruncatedOverflowChainIsCorrupt(): Unit \ Assert =
    // Cut the file after page 2 so the overflow chain runs off the end of the file.
    let bytes = Fixtures.bytes(Fixtures.overflow());
    let cut = Vector.slice(start = 0, end = 2 * 512, bytes);
    let result = run {
        Emit.count(() -> BTree.tableScan(2))
    } with Pager.runWithBytes(cut)
      with Fail.toResult;
    match result {
        case Err(SqlError.Corrupt(_)) => ()
        case Ok(n)                    => Assert.fail("expected Corrupt, scanned ${n} rows")
        case Err(e)                   => Assert.fail(SqlError.message(e))
    }

@Test
def btreeTinySeek(): Unit \ Assert =
    let result = run {
        (Option.map(p -> SqlSlop.Record.decode(p), BTree.tableSeek(2, -7i64)),
         Option.map(p -> SqlSlop.Record.decode(p), BTree.tableSeek(2, 1000000i64)),
         BTree.tableSeek(2, 0i64), BTree.tableSeek(2, 4i64), BTree.tableSeek(2, -8i64), BTree.tableSeek(2, 1000001i64))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    match result {
        case Err(e) => Assert.fail(SqlError.message(e))
        case Ok((a, b, c, d, e, f)) =>
            Assert.assertEq(expected = Some(SqlSlop.Value.Value.Text("negative rowid")), Option.map(v -> Vector.get(1, v), a));
            Assert.assertEq(expected = Some(SqlSlop.Value.Value.Integer(-129i64)), Option.map(v -> Vector.get(4, v), b));
            Assert.assertEq(expected = (None, None, None, None), (c, d, e, f))
    }

@Test
def btreeFreelistFixtureScansSurvivor(): Unit \ Assert =
    // The dropped table's pages are on the freelist; the surviving table is still readable.
    let result = run {
        let entries = SqlSlop.Schema.load();
        let keep = Option.getWithDefault(0, Option.map(e -> e#rootPage, SqlSlop.Schema.findTable("keep", entries)));
        Emit.collect(() -> BTree.tableScan(keep))
            |> List.map(row -> SqlSlop.Record.decode(snd(row)))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.freelist()))
      with Fail.toResult;
    Assert.assertEq(expected = Ok(Vector#{SqlSlop.Value.Value.Text("still here")} :: Nil), result)
