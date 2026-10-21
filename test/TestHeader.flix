use SqlSlop.Header
use SqlSlop.SqlError.SqlError

def parseFixture(f: Fixtures.Fixture): Result[SqlError, Header.Header] =
    Header.parse(Fixtures.bytes(f))

def describe(r: Result[SqlError, Header.Header]): String = match r {
    case Ok(h)  => "Ok(header with page size ${h#pageSize})"
    case Err(e) => "Err(${e})"
}

def assertMatchesFixture(f: Fixtures.Fixture): Unit \ Assert = match parseFixture(f) {
    case Err(e) => Assert.fail("${f#name}: ${SqlError.message(e)}")
    case Ok(h) =>
        Assert.assertEq(expected = f#pageSize, h#pageSize);
        Assert.assertEq(expected = f#pageCount, h#pageCount);
        Assert.assertEq(expected = f#freelistCount, h#freelistCount);
        Assert.assertEq(expected = f#schemaCookie, h#schemaCookie);
        Assert.assertEq(expected = f#userVersion, h#userVersion);
        Assert.assertEq(expected = f#applicationId, h#applicationId);
        Assert.assertEq(expected = f#encoding, Header.encodingName(h#textEncoding));
        Assert.assertEq(expected = 0, h#reservedBytes);
        Assert.assertEq(expected = 1, h#writeVersion);
        Assert.assertEq(expected = 1, h#readVersion);
        Assert.assertEq(expected = 4, h#schemaFormat)
}

@Test
def headerTinyMatchesPragmas(): Unit \ Assert = assertMatchesFixture(Fixtures.tiny())

@Test
def headerFreelistMatchesPragmas(): Unit \ Assert = assertMatchesFixture(Fixtures.freelist())

@Test
def headerFreelistHasFreePages(): Unit \ Assert = match parseFixture(Fixtures.freelist()) {
    case Ok(h)  =>
        Assert.assertTrue(h#freelistCount > 0);
        Assert.assertTrue(h#firstFreelistTrunk > 1);
        Assert.assertTrue(h#firstFreelistTrunk <= h#pageCount)
    case Err(e) => Assert.fail(SqlError.message(e))
}

@Test
def headerRejectsUtf16(): Unit \ Assert = match parseFixture(Fixtures.utf16()) {
    case Err(SqlError.Unsupported(msg)) => Assert.assertTrue(String.contains(substr = "UTF-16le", msg))
    case other                          => Assert.fail("expected Unsupported, got ${describe(other)}")
}

@Test
def headerRejectsShortInput(): Unit \ Assert = match Header.parse(Vector.slice(start = 0, end = 99, Fixtures.bytes(Fixtures.tiny()))) {
    case Err(SqlError.Corrupt(_)) => ()
    case other                    => Assert.fail("expected Corrupt, got ${describe(other)}")
}

@Test
def headerRejectsBadMagic(): Unit \ Assert =
    let bytes = Fixtures.bytes(Fixtures.tiny());
    let bad = Vector.map(b -> if (b == 83i8) 115i8 else b, bytes); // 'S' -> 's'
    match Header.parse(bad) {
        case Err(SqlError.Corrupt(msg)) => Assert.assertTrue(String.contains(substr = "magic", msg))
        case other                      => Assert.fail("expected Corrupt, got ${describe(other)}")
    }

@Test
def headerRejectsBadPageSize(): Unit \ Assert =
    // Patch bytes 16..17 to 0x0300 = 768: not a power of two.
    let patched = Vector.mapWithIndex((i, b) -> if (i == 16) 3i8 else if (i == 17) 0i8 else b, Fixtures.bytes(Fixtures.tiny()));
    match Header.parse(patched) {
        case Err(SqlError.Corrupt(msg)) => Assert.assertTrue(String.contains(substr = "page size", msg))
        case other                      => Assert.fail("expected Corrupt, got ${describe(other)}")
    }

@Test
def headerPageSizeOneMeans65536(): Unit \ Assert =
    // Patch bytes 16..17 to 0x0001 on an otherwise valid header.
    let patched = Vector.mapWithIndex((i, b) -> if (i == 16) 0i8 else if (i == 17) 1i8 else b, Fixtures.bytes(Fixtures.tiny()));
    match Header.parse(patched) {
        case Ok(h)  => Assert.assertEq(expected = 65536, h#pageSize)
        case Err(e) => Assert.fail(SqlError.message(e))
    }

@Test
def headerPageCountFallsBackToFileLength(): Unit \ Assert =
    // Zero the in-header page count (bytes 28..31): the count must then come from the length.
    let bytes = Fixtures.bytes(Fixtures.tiny());
    let patched = Vector.mapWithIndex((i, b) -> if (i >= 28 and i < 32) 0i8 else b, bytes);
    match Header.parse(patched) {
        case Ok(h)  =>
            Assert.assertEq(expected = 0, h#pageCountInHeader);
            Assert.assertEq(expected = Vector.length(bytes) / 512, h#pageCount)
        case Err(e) => Assert.fail(SqlError.message(e))
    }

@Test
def headerPageSize64kFile(): Unit \ {Assert, Fs.FileRead} = match Fs.FileRead.readBytes(Fixtures.pageSize64kPath()) {
    case Err(e)    => Assert.fail("${e}")
    case Ok(bytes) => match Header.parse(bytes) {
        case Ok(h)  =>
            Assert.assertEq(expected = 65536, h#pageSize);
            Assert.assertEq(expected = 65536, Header.usableSize(h));
            Assert.assertEq(expected = Fixtures.pageSize64kPageCount(), h#pageCount);
            Assert.assertEq(expected = Fixtures.pageSize64kUserVersion(), h#userVersion)
        case Err(e) => Assert.fail(SqlError.message(e))
    }
}

@Test
def headerSqliteVersionString(): Unit \ Assert =
    Assert.assertEq(expected = "3.40.1", Header.sqliteVersionString(3040001));
    Assert.assertEq(expected = "3.7.16", Header.sqliteVersionString(3007016))

@Test
def headerEncodingNames(): Unit \ Assert =
    Assert.assertEq(expected = "UTF-8", Header.encodingName(1));
    Assert.assertEq(expected = "UTF-16be", Header.encodingName(3));
    Assert.assertEq(expected = "unknown (9)", Header.encodingName(9))
