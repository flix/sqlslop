use SqlSlop.Bytes
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.SqlError.SqlError

@Test
def pagerServesHeaderAndPages(): Unit \ Assert =
    let fixture = Fixtures.tiny();
    let result = run {
        let p1 = Pager.page(1);
        let pLast = Pager.page(Pager.pageCount());
        (Pager.pageSize(), Pager.pageCount(), Pager.usableSize(), Bytes.sliceStr(0, 15, p1), Vector.length(pLast))
    } with Pager.runWithBytes(Fixtures.bytes(fixture))
      with Fail.toResult;
    Assert.assertEq(expected = Ok((512, fixture#pageCount, 512, "SQLite format 3", 512)), result)

@Test
def pagerPagesAreDisjointSlices(): Unit \ Assert =
    let bytes = Fixtures.bytes(Fixtures.tiny());
    let result = run {
        Vector.range(1, Pager.pageCount() + 1)
            |> Vector.map(n -> Pager.page(n))
            |> Vector.foldLeft((acc, p) -> Vector.append(acc, p), Vector.empty())
    } with Pager.runWithBytes(bytes)
      with Fail.toResult;
    Assert.assertEq(expected = Ok(bytes), result)

@Test
def pagerRejectsPageZero(): Unit \ Assert =
    let result = run {
        Pager.page(0)
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    match result {
        case Err(SqlError.Corrupt(msg)) => Assert.assertTrue(String.contains(substr = "out of range", msg))
        case other                      => Assert.fail("expected Corrupt, got ${other}")
    }

@Test
def pagerRejectsPagePastEnd(): Unit \ Assert =
    let fixture = Fixtures.tiny();
    let result = run {
        Pager.page(fixture#pageCount + 1)
    } with Pager.runWithBytes(Fixtures.bytes(fixture))
      with Fail.toResult;
    Assert.assertTrue(Result.isErr(result))

@Test
def pagerRejectsTruncatedFile(): Unit \ Assert =
    // Keep the header's page count but drop the last page's bytes.
    let bytes = Fixtures.bytes(Fixtures.tiny());
    let truncated = Vector.slice(start = 0, end = Vector.length(bytes) - 1, bytes);
    let result = run {
        Pager.page(Pager.pageCount())
    } with Pager.runWithBytes(truncated)
      with Fail.toResult;
    match result {
        case Err(SqlError.Corrupt(msg)) => Assert.assertTrue(String.contains(substr = "truncated", msg))
        case other                      => Assert.fail("expected Corrupt, got ${other}")
    }

@Test
def pagerRejectsInvalidHeader(): Unit \ Assert =
    let result = run {
        Pager.pageSize()
    } with Pager.runWithBytes(Vector#{1i8, 2i8, 3i8})
      with Fail.toResult;
    Assert.assertTrue(Result.isErr(result))

@Test
def pagerPropagatesUnsupportedEncoding(): Unit \ Assert =
    let result = run {
        Pager.pageSize()
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.utf16()))
      with Fail.toResult;
    match result {
        case Err(SqlError.Unsupported(_)) => ()
        case other                        => Assert.fail("expected Unsupported, got ${other}")
    }

@Test
def pagerCacheReturnsSamePagesAndReadsOnce(): Unit \ Assert =
    let result = run {
        Pager.withCounting(() -> Pager.withCache(() -> {
            let a = Pager.page(1);
            let b = Pager.page(2);
            let c = Pager.page(1);
            let d = Pager.page(2);
            (a == c, b == d, a != b)
        }))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    Assert.assertEq(expected = Ok(((true, true, true), 2)), result)

@Test
def pagerCountingCountsEveryRead(): Unit \ Assert =
    let result = run {
        Pager.withCounting(() -> {
            let _ = Pager.page(1);
            let _ = Pager.page(1);
            Pager.pageCount()
        })
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    Assert.assertEq(expected = Ok((Fixtures.tiny()#pageCount, 2)), result)

@Test
def pagerFileReadMissingFileIsIoError(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        Pager.pageSize()
    } with Pager.runWithFileRead("test/fixtures/does-not-exist.db")
      with Fail.toResult;
    match result {
        case Err(SqlError.Io(_)) => ()
        case other               => Assert.fail("expected Io, got ${other}")
    }

@Test
def pagerFileRead64kPages(): Unit \ {Assert, Fs.FileRead} =
    let result = run {
        (Pager.pageSize(), Pager.pageCount(), Vector.length(Pager.page(Pager.pageCount())))
    } with Pager.runWithFileRead(Fixtures.pageSize64kPath())
      with Fail.toResult;
    Assert.assertEq(expected = Ok((65536, Fixtures.pageSize64kPageCount(), 65536)), result)
