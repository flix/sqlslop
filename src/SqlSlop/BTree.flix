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
    /// every `(rowid, payload)`.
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
    /// Decodes the table-leaf cell at `offset`: payload size, rowid, payload.
    /// Payloads that spill into overflow pages are not supported yet.
    ///
    pub def tableLeafCell(usable: Int32, offset: Int32, page: Vector[Int8]): Row \ Fail =
        let (payloadSize, n1) = Bytes.varint(offset, page);
        let (rowid, n2) = Bytes.varint(offset + n1, page);
        let start = offset + n1 + n2;
        let maxLocal = Int32.toInt64(usable - 35);
        if (payloadSize > maxLocal)
            Fail.unsupported("payload of ${payloadSize} bytes uses overflow pages (not implemented until milestone 3)")
        else {
            let size = Int64.clampToInt32(min = 0, max = Int32.maxValue(), payloadSize);
            if (start + size > Vector.length(page)) Fail.corrupt("cell payload at ${offset} runs past the end of the page")
            else (rowid, Bytes.slice(start, size, page))
        }

    ///
    /// Decodes the table-interior cell at `offset`: left child page and key.
    ///
    pub def tableInteriorCell(offset: Int32, page: Vector[Int8]): (Int32, Int64) =
        let (key, _) = Bytes.varint(offset + 4, page);
        (Bytes.i32be(offset, page), key)

}
