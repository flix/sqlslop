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
