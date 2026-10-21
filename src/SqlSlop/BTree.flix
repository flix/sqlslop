///
/// B-tree pages and cursors over them.
///
/// Page layout follows https://www.sqlite.org/fileformat2.html#b_tree_pages:
/// an 8-byte header (12 for interior pages) at offset 0, or at offset 100 on
/// page 1, followed by the cell pointer array; cells live at the end of the
/// page. The tree is immutable, so cursors are plain recursive traversals
/// that hand out rows through `Emit`.
///
pub mod SqlSlop.BTree {

    use SqlSlop.Bytes
    use SqlSlop.Emit.Emit
    use SqlSlop.Fail
    use SqlSlop.Fail.Fail
    use SqlSlop.Pager
    use SqlSlop.Pager.Pager

    pub enum PageType with Eq, ToString {
        case TableLeaf
        case TableInterior
        case IndexLeaf
        case IndexInterior
    }

    pub type alias PageHeader = {
        pageType = PageType,
        // Offset of the page header within the page: 100 on page 1, else 0.
        headerOffset = Int32,
        // 8 for leaves, 12 for interior pages.
        headerSize = Int32,
        cellCount = Int32,
        // Start of the cell content area; the on-disk value 0 means 65536.
        cellContentStart = Int32,
        // Page number of the rightmost child; 0 for leaves.
        rightmostChild = Int32
    }

    ///
    /// A row of a table b-tree: the rowid and the record payload.
    ///
    pub type alias Row = (Int64, Vector[Int8])

    ///
    /// Parses the b-tree page header of page `pageNo` from its bytes.
    ///
    pub def parsePageHeader(pageNo: Int32, page: Vector[Int8]): PageHeader \ Fail =
        let off = if (pageNo == 1) 100 else 0;
        if (Vector.length(page) < off + 12) Fail.corrupt("page ${pageNo} is too small to hold a b-tree header")
        else {
            let flag = Bytes.u8(off, page);
            let pageType = match flag {
                case 0x0d => PageType.TableLeaf
                case 0x05 => PageType.TableInterior
                case 0x0a => PageType.IndexLeaf
                case 0x02 => PageType.IndexInterior
                case _    => Fail.corrupt("page ${pageNo} has unknown b-tree page type 0x${Int32.toString(flag)}")
            };
            let interior = pageType == PageType.TableInterior or pageType == PageType.IndexInterior;
            let rawStart = Bytes.u16be(off + 5, page);
            {
                pageType = pageType,
                headerOffset = off,
                headerSize = if (interior) 12 else 8,
                cellCount = Bytes.u16be(off + 3, page),
                cellContentStart = if (rawStart == 0) 65536 else rawStart,
                rightmostChild = if (interior) Bytes.i32be(off + 8, page) else 0
            }
        }

    ///
    /// Returns the offset within the page of cell `i` (0-based).
    ///
    pub def cellOffset(hdr: PageHeader, i: Int32, page: Vector[Int8]): Int32 \ Fail =
        if (i < 0 or i >= hdr#cellCount) Fail.corrupt("cell index ${i} out of range 0..${hdr#cellCount - 1}")
        else {
            let ptr = Bytes.u16be(hdr#headerOffset + hdr#headerSize + 2 * i, page);
            if (ptr < hdr#headerOffset + hdr#headerSize or ptr >= Vector.length(page))
                Fail.corrupt("cell pointer ${ptr} points outside the page")
            else ptr
        }

    ///
    /// Walks the table b-tree rooted at `root` in rowid order, emitting
    /// every `(rowid, payload)`. Overflowed payloads are reassembled.
    ///
    pub def tableScan(root: Int32): Unit \ {Emit[Row], Pager, Fail} =
        let page = Pager.page(root);
        let hdr = parsePageHeader(root, page);
        match hdr#pageType {
            case PageType.TableLeaf =>
                let usable = Pager.usableSize();
                Vector.forEach(i -> Emit.emit(tableLeafCell(usable, cellOffset(hdr, i, page), page)),
                    Vector.range(0, hdr#cellCount))
            case PageType.TableInterior =>
                Vector.forEach(i -> {
                    let (child, _key) = tableInteriorCell(cellOffset(hdr, i, page), page);
                    tableScan(child)
                }, Vector.range(0, hdr#cellCount));
                tableScan(hdr#rightmostChild)
            case other => Fail.corrupt("page ${root} is a ${other} page, expected a table page")
        }

    ///
    /// Calls `f` on every row of the table b-tree rooted at `root`, in rowid
    /// order. This bridges `Emit[Row]` to callers that emit a different type.
    ///
    pub def forEachRow(root: Int32, f: Row -> Unit \ ef): Unit \ {ef, Pager, Fail} =
        run {
            tableScan(root)
        } with handler Emit {
            def emit(row, k) = { f(row); k() }
        }

    ///
    /// Looks up `rowid` in the table b-tree rooted at `root`, descending by
    /// binary search over the keys of each page. Returns the record payload.
    ///
    pub def tableSeek(root: Int32, rowid: Int64): Option[Vector[Int8]] \ {Pager, Fail} =
        let page = Pager.page(root);
        let hdr = parsePageHeader(root, page);
        match hdr#pageType {
            case PageType.TableLeaf =>
                let i = lowerBound(hdr#cellCount, j -> leafRowid(cellOffset(hdr, j, page), page), rowid);
                if (i < hdr#cellCount and leafRowid(cellOffset(hdr, i, page), page) == rowid)
                    Some(snd(tableLeafCell(Pager.usableSize(), cellOffset(hdr, i, page), page)))
                else
                    None
            case PageType.TableInterior =>
                // Cell i's left child holds rowids <= key i; anything larger is right of it.
                let i = lowerBound(hdr#cellCount, j -> snd(tableInteriorCell(cellOffset(hdr, j, page), page)), rowid);
                let child = if (i < hdr#cellCount) fst(tableInteriorCell(cellOffset(hdr, i, page), page)) else hdr#rightmostChild;
                tableSeek(child, rowid)
            case other => Fail.corrupt("page ${root} is a ${other} page, expected a table page")
        }

    ///
    /// Decodes the table-leaf cell at `offset`: payload size, rowid, payload.
    /// Payloads larger than the page's local maximum continue in a chain
    /// of overflow pages, which are read through `Pager` and reassembled.
    ///
    pub def tableLeafCell(usable: Int32, offset: Int32, page: Vector[Int8]): Row \ {Pager, Fail} =
        let (payloadSize, n1) = Bytes.varint(offset, page);
        let (rowid, n2) = Bytes.varint(offset + n1, page);
        let start = offset + n1 + n2;
        if (payloadSize < 0i64 or payloadSize > 2147483647i64) Fail.corrupt("cell at ${offset} has payload size ${payloadSize}")
        else {
            let p = Int64.clampToInt32(min = 0, max = Int32.maxValue(), payloadSize);
            let local = localPayloadSize(usable, p);
            if (local == p) {
                if (start + p > Vector.length(page)) Fail.corrupt("cell payload at ${offset} runs past the end of the page")
                else (rowid, Bytes.slice(start, p, page))
            } else {
                if (start + local + 4 > Vector.length(page)) Fail.corrupt("cell payload at ${offset} runs past the end of the page")
                else {
                    let first = Bytes.i32be(start + local, page);
                    let rest = readOverflow(usable, first, p - local);
                    (rowid, Vector.append(Bytes.slice(start, local, page), rest))
                }
            }
        }

    ///
    /// How many bytes of a `payload`-byte table-leaf cell are stored on the
    /// page itself, per the file format's `U`, `P`, `X`, `M`, `K` rule.
    ///
    pub def localPayloadSize(usable: Int32, payload: Int32): Int32 =
        localSize(usable, payload, usable - 35)

    ///
    /// The same rule for index cells, whose maximum local size is smaller.
    ///
    pub def indexLocalPayloadSize(usable: Int32, payload: Int32): Int32 =
        localSize(usable, payload, ((usable - 12) * 64) / 255 - 23)

    def localSize(usable: Int32, payload: Int32, x: Int32): Int32 =
        if (payload <= x) payload
        else {
            let m = ((usable - 12) * 32) / 255 - 23;
            let k = m + Int32.remainder(payload - m, usable - 4);
            if (k <= x) k else m
        }

    ///
    /// An index entry: the indexed values followed by the rowid.
    ///
    pub type alias IndexEntry = Vector[SqlSlop.Value.Value]

    ///
    /// Calls `f` on every entry of the index b-tree rooted at `root` whose
    /// key lies within the bounds, in index order. A bound is a key prefix
    /// with an inclusive flag; `cmp(entry, prefix)` compares an entry with a
    /// prefix (prefix order, so equal means "has this prefix"). Subtrees
    /// below the lower bound are skipped and the walk stops past the upper one.
    ///
    pub def forEachIndexEntry(root: Int32, lower: Option[(List[SqlSlop.Value.Value], Bool)], upper: Option[(List[SqlSlop.Value.Value], Bool)],
                              cmp: (IndexEntry, List[SqlSlop.Value.Value]) -> Comparison, f: IndexEntry -> Unit \ ef): Unit \ {ef, Pager, Fail} = region rc {
        let done = Ref.fresh(rc, false);
        let usable = Pager.usableSize();
        // Is `entry` at or above the lower bound?
        let aboveLower = entry -> match lower {
            case None => true
            case Some((key, inclusive)) => match cmp(entry, key) {
                case Comparison.LessThan => false
                case Comparison.EqualTo  => inclusive
                case Comparison.GreaterThan => true
            }
        };
        // Is `entry` past the upper bound?
        let pastUpper = entry -> match upper {
            case None => false
            case Some((key, inclusive)) => match cmp(entry, key) {
                case Comparison.GreaterThan => true
                case Comparison.EqualTo  => not inclusive
                case Comparison.LessThan => false
            }
        };
        def visit(pageNo) = {
            if (Ref.get(done)) ()
            else {
                let page = Pager.page(pageNo);
                let hdr = parsePageHeader(pageNo, page);
                match hdr#pageType {
                    case PageType.IndexLeaf =>
                        def cells(i) = {
                            if (i >= hdr#cellCount or Ref.get(done)) ()
                            else {
                                let entry = indexCellEntry(usable, false, cellOffset(hdr, i, page), page);
                                if (pastUpper(entry)) Ref.put(true, done)
                                else {
                                    if (aboveLower(entry)) f(entry) else ();
                                    cells(i + 1)
                                }
                            }
                        };
                        cells(0)
                    case PageType.IndexInterior =>
                        def cells(i) = {
                            if (i >= hdr#cellCount or Ref.get(done)) ()
                            else {
                                let off = cellOffset(hdr, i, page);
                                let child = Bytes.i32be(off, page);
                                let entry = indexCellEntry(usable, true, off, page);
                                // the left child holds keys <= this entry: skip it when the entry is below the bound
                                let belowLower = match lower {
                                    case None => false
                                    case Some((key, _)) => cmp(entry, key) == Comparison.LessThan
                                };
                                if (belowLower) cells(i + 1)
                                else {
                                    visit(child);
                                    if (Ref.get(done)) ()
                                    else if (pastUpper(entry)) Ref.put(true, done)
                                    else {
                                        if (aboveLower(entry)) f(entry) else ();
                                        cells(i + 1)
                                    }
                                }
                            }
                        };
                        cells(0);
                        if (Ref.get(done)) () else visit(hdr#rightmostChild)
                    case other => Fail.corrupt("page ${pageNo} is a ${other} page, expected an index page")
                }
            }
        };
        visit(root)
    }

    ///
    /// Decodes the index cell at `offset` (interior cells start with a
    /// 4-byte child pointer) into its record values.
    ///
    def indexCellEntry(usable: Int32, interior: Bool, offset: Int32, page: Vector[Int8]): IndexEntry \ {Pager, Fail} =
        let start0 = if (interior) offset + 4 else offset;
        let (payloadSize, n1) = Bytes.varint(start0, page);
        let start = start0 + n1;
        if (payloadSize < 0i64 or payloadSize > 2147483647i64) Fail.corrupt("index cell at ${offset} has payload size ${payloadSize}")
        else {
            let p = Int64.clampToInt32(min = 0, max = Int32.maxValue(), payloadSize);
            let local = indexLocalPayloadSize(usable, p);
            let payload =
                if (local == p) {
                    if (start + p > Vector.length(page)) Fail.corrupt("index cell payload at ${offset} runs past the end of the page")
                    else Bytes.slice(start, p, page)
                } else {
                    if (start + local + 4 > Vector.length(page)) Fail.corrupt("index cell payload at ${offset} runs past the end of the page")
                    else Vector.append(Bytes.slice(start, local, page), readOverflow(usable, Bytes.i32be(start + local, page), p - local))
                };
            SqlSlop.Record.decode(payload)
        }

    ///
    /// Follows the overflow chain starting at page `first`, collecting
    /// `remaining` bytes. Each overflow page starts with the number of the
    /// next page (0 at the end) followed by `usable - 4` bytes of content.
    ///
    def readOverflow(usable: Int32, first: Int32, remaining: Int32): Vector[Int8] \ {Pager, Fail} =
        let limit = Pager.pageCount();
        def loop(pageNo, rem, hops, acc) = {
            if (rem <= 0) Vector.flatten(List.toVector(List.reverse(acc)))
            else if (pageNo <= 0) Fail.corrupt("overflow chain ends with ${rem} bytes missing")
            else if (hops > limit) Fail.corrupt("overflow chain starting at page ${first} is cyclic")
            else {
                let pg = Pager.page(pageNo);
                let take = Int32.min(rem, usable - 4);
                loop(Bytes.i32be(0, pg), rem - take, hops + 1, Bytes.slice(4, take, pg) :: acc)
            }
        };
        loop(first, remaining, 0, Nil)

    ///
    /// The rowid of the table-leaf cell at `offset`, without its payload.
    ///
    def leafRowid(offset: Int32, page: Vector[Int8]): Int64 =
        let (_, n1) = Bytes.varint(offset, page);
        fst(Bytes.varint(offset + n1, page))

    ///
    /// The smallest `i` in `0..n` with `keyAt(i) >= target`, or `n`; keys ascend.
    ///
    def lowerBound(n: Int32, keyAt: Int32 -> Int64 \ ef, target: Int64): Int32 \ ef =
        def go(lo, hi) = {
            if (lo >= hi) lo
            else {
                let mid = lo + (hi - lo) / 2;
                if (keyAt(mid) < target) go(mid + 1, hi) else go(lo, mid)
            }
        };
        go(0, n)

    ///
    /// Decodes the table-interior cell at `offset`: left child page and key.
    ///
    pub def tableInteriorCell(offset: Int32, page: Vector[Int8]): (Int32, Int64) =
        let (key, _) = Bytes.varint(offset + 4, page);
        (Bytes.i32be(offset, page), key)

}
