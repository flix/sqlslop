///
/// The 100-byte header at the start of every SQLite 3 database file.
///
/// Field offsets follow https://www.sqlite.org/fileformat2.html#the_database_header.
///
pub mod SqlSlop.Header {

    use SqlSlop.Bytes
    use SqlSlop.SqlError.SqlError

    pub type alias Header = {
        // Bytes per page, 512..65536 (the on-disk value 1 means 65536).
        pageSize = Int32,
        // Bytes reserved at the end of each page; usable size is `pageSize - reservedBytes`.
        reservedBytes = Int32,
        // File format write version: 1 = legacy (rollback journal), 2 = WAL.
        writeVersion = Int32,
        // File format read version: 1 = legacy, 2 = WAL.
        readVersion = Int32,
        // Incremented on every transaction that changes the file.
        changeCounter = Int64,
        // The "in-header database size", trusted only when valid (see `pageCount`).
        pageCountInHeader = Int32,
        // The number of pages in the file.
        pageCount = Int32,
        // First page of the freelist trunk, or 0.
        firstFreelistTrunk = Int32,
        // Total number of freelist pages.
        freelistCount = Int32,
        // Incremented whenever the schema changes.
        schemaCookie = Int32,
        // Schema format number, 1..4.
        schemaFormat = Int32,
        // Suggested page cache size (`PRAGMA default_cache_size`).
        defaultCacheSize = Int32,
        // Largest root b-tree page when auto-vacuum is on, else 0.
        largestRootPage = Int32,
        // Text encoding: 1 = UTF-8, 2 = UTF-16le, 3 = UTF-16be.
        textEncoding = Int32,
        // `PRAGMA user_version`.
        userVersion = Int32,
        // Non-zero when incremental vacuum is on.
        incrementalVacuum = Int32,
        // `PRAGMA application_id`.
        applicationId = Int32,
        // The change counter value for which `pageCountInHeader` and the
        // SQLite version number are valid.
        versionValidFor = Int64,
        // `SQLITE_VERSION_NUMBER` of the library that last wrote the file.
        sqliteVersion = Int32
    }

    ///
    /// The text encoding code for UTF-8.
    ///
    pub def utf8(): Int32 = 1

    ///
    /// Parses the header at the start of `bytes`, which is the whole file
    /// (or at least its first 100 bytes). The page count is taken from the
    /// header when the header says it is valid and otherwise derived from
    /// the length of `bytes`, as SQLite does.
    ///
    /// Fails with `Corrupt` on a bad magic string or impossible field values,
    /// and with `Unsupported` for anything other than UTF-8 text.
    ///
    pub def parse(bytes: Vector[Int8]): Result[SqlError, Header] =
        if (Vector.length(bytes) < 100)
            Err(SqlError.Corrupt("file is shorter than the 100-byte header"))
        else if (not hasMagic(bytes))
            Err(SqlError.Corrupt("not an SQLite 3 database (bad magic string)"))
        else {
            let rawPageSize = Bytes.u16be(16, bytes);
            let pageSize = if (rawPageSize == 1) 65536 else rawPageSize;
            let reservedBytes = Bytes.u8(20, bytes);
            let changeCounter = Bytes.u32be(24, bytes);
            let versionValidFor = Bytes.u32be(92, bytes);
            let pageCountInHeader = Bytes.i32be(28, bytes);
            let textEncoding = Bytes.i32be(56, bytes);
            let schemaFormat = Bytes.i32be(44, bytes);
            let pageCountFromLength = Vector.length(bytes) / pageSize;
            let headerCountValid = pageCountInHeader > 0 and changeCounter == versionValidFor;
            if (not isPowerOfTwo(pageSize) or pageSize < 512)
                Err(SqlError.Corrupt("invalid page size ${rawPageSize}"))
            else if (Bytes.u8(21, bytes) != 64 or Bytes.u8(22, bytes) != 32 or Bytes.u8(23, bytes) != 32)
                Err(SqlError.Corrupt("invalid payload fractions at offsets 21..23"))
            else if (reservedBytes >= pageSize - 480)
                Err(SqlError.Corrupt("reserved bytes per page (${reservedBytes}) leave no usable space"))
            else if (schemaFormat < 0 or schemaFormat > 4)
                Err(SqlError.Corrupt("unknown schema format ${schemaFormat}"))
            else if (textEncoding != utf8())
                Err(SqlError.Unsupported("text encoding ${encodingName(textEncoding)}; only UTF-8 databases are supported"))
            else
                Ok({
                    pageSize = pageSize,
                    reservedBytes = reservedBytes,
                    writeVersion = Bytes.u8(18, bytes),
                    readVersion = Bytes.u8(19, bytes),
                    changeCounter = changeCounter,
                    pageCountInHeader = pageCountInHeader,
                    pageCount = if (headerCountValid) pageCountInHeader else pageCountFromLength,
                    firstFreelistTrunk = Bytes.i32be(32, bytes),
                    freelistCount = Bytes.i32be(36, bytes),
                    schemaCookie = Bytes.i32be(40, bytes),
                    schemaFormat = schemaFormat,
                    defaultCacheSize = Bytes.i32be(48, bytes),
                    largestRootPage = Bytes.i32be(52, bytes),
                    textEncoding = textEncoding,
                    userVersion = Bytes.i32be(60, bytes),
                    incrementalVacuum = Bytes.i32be(64, bytes),
                    applicationId = Bytes.i32be(68, bytes),
                    versionValidFor = versionValidFor,
                    sqliteVersion = Bytes.i32be(96, bytes)
                })
        }

    ///
    /// Returns the number of bytes of each page that hold content.
    ///
    pub def usableSize(h: Header): Int32 = h#pageSize - h#reservedBytes

    ///
    /// Returns the name of a text encoding code, e.g. `"UTF-8"`.
    ///
    pub def encodingName(code: Int32): String = match code {
        case 1 => "UTF-8"
        case 2 => "UTF-16le"
        case 3 => "UTF-16be"
        case _ => "unknown (${code})"
    }

    ///
    /// Renders an `SQLITE_VERSION_NUMBER` such as `3040001` as `"3.40.1"`.
    ///
    pub def sqliteVersionString(n: Int32): String =
        let major = n / 1000000;
        let minor = (n / 1000) `Int32.remainder` 1000;
        let patch = n `Int32.remainder` 1000;
        "${major}.${minor}.${patch}"

    ///
    /// Returns `true` if `bytes` starts with `"SQLite format 3\u0000"`.
    ///
    def hasMagic(bytes: Vector[Int8]): Bool =
        Bytes.sliceStr(0, 15, bytes) == "SQLite format 3" and Bytes.u8(15, bytes) == 0

    def isPowerOfTwo(n: Int32): Bool =
        n > 0 and Int32.bitwiseAnd(n, n - 1) == 0

}
