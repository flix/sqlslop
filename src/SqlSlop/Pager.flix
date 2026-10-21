///
/// Page access as an effect.
///
/// Everything above this layer asks for pages by number (1-based, as in
/// SQLite) and never sees the file. The handlers here serve pages from an
/// in-memory copy of the whole file; a ranged-read handler can be added
/// later without changing anything above.
///
pub mod SqlSlop.Pager {

    use Fs.FileRead
    use SqlSlop.Fail.Fail
    use SqlSlop.Header.Header
    use SqlSlop.SqlError.SqlError

    pub eff Pager {
        // The parsed database header.
        def header(): Header
        // The bytes of page `n`, `1 <= n <= pageCount`.
        def page(n: Int32): Vector[Int8]
    }

    ///
    /// Returns the page size in bytes.
    ///
    pub def pageSize(): Int32 \ Pager = (Pager.header())#pageSize

    ///
    /// Returns the number of pages in the database.
    ///
    pub def pageCount(): Int32 \ Pager = (Pager.header())#pageCount

    ///
    /// Returns the number of usable bytes per page (page size minus reserved bytes).
    ///
    pub def usableSize(): Int32 \ Pager = SqlSlop.Header.usableSize(Pager.header())

    ///
    /// Handles `Pager` by serving pages from `bytes`, the complete contents
    /// of a database file. Fails if the header is invalid or a page is
    /// requested that the file does not contain.
    ///
    pub def runWithBytes(bytes: Vector[Int8], f: Unit -> a \ ef): a \ (ef - Pager) + Fail =
        match SqlSlop.Header.parse(bytes) {
            case Err(e) => Fail.fail(e)
            case Ok(h) =>
                let size = h#pageSize;
                let count = h#pageCount;
                run {
                    f()
                } with handler Pager {
                    def header(k) = k(h)
                    def page(n, k) =
                        if (n < 1 or n > count)
                            SqlSlop.Fail.corrupt("page ${n} is out of range 1..${count}")
                        else if (n * size > Vector.length(bytes))
                            SqlSlop.Fail.corrupt("file is truncated: page ${n} is missing")
                        else
                            k(Vector.slice(start = (n - 1) * size, end = n * size, bytes))
                }
        }

    ///
    /// Handles `Pager` by reading the file at `path` once and then serving
    /// pages from memory. Fails with `SqlError.Io` if the file cannot be read.
    ///
    pub def runWithFileRead(path: String, f: Unit -> a \ ef): a \ (ef - Pager) + {Fail, FileRead} =
        match FileRead.readBytes(path) {
            case Err(e)     => Fail.fail(SqlError.Io(e))
            case Ok(bytes)  => runWithBytes(bytes, f)
        }

    ///
    /// Middleware that remembers every page it has served, so that repeated
    /// requests for the same page reach the underlying handler only once.
    ///
    pub def withCache(f: Unit -> a \ ef): a \ (ef - Pager) + Pager = region rc {
        let cache = MutMap.empty(rc);
        run {
            f()
        } with handler Pager {
            def header(k) = k(Pager.header())
            def page(n, k) = match MutMap.get(n, cache) {
                case Some(p) => k(p)
                case None =>
                    let p = Pager.page(n);
                    MutMap.put(n, p, cache);
                    k(p)
            }
        }
    }

    ///
    /// Middleware that counts how many pages are requested from the
    /// underlying handler, for tests that assert an access path touches few
    /// pages. Returns the result of `f` together with the count.
    ///
    pub def withCounting(f: Unit -> a \ ef): (a, Int32) \ (ef - Pager) + Pager = region rc {
        let counter = Ref.fresh(rc, 0);
        let result = run {
            f()
        } with handler Pager {
            def header(k) = k(Pager.header())
            def page(n, k) = {
                Ref.put(Ref.get(counter) + 1, counter);
                k(Pager.page(n))
            }
        };
        (result, Ref.get(counter))
    }

}
