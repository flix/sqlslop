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
def btreeOverflowIsReportedNotGarbled(): Unit \ Assert =
    let result = run {
        Emit.count(() -> BTree.tableScan(2))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.overflow()))
      with Fail.toResult;
    match result {
        case Err(SqlError.Unsupported(msg)) => Assert.assertTrue(String.contains(substr = "overflow", msg))
        case Ok(n)                          => Assert.fail("expected Unsupported, scanned ${n} rows")
        case Err(e)                         => Assert.fail(SqlError.message(e))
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
