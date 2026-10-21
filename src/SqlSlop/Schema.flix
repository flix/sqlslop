///
/// The `sqlite_schema` table: one entry per table, index, view and trigger,
/// stored in the table b-tree rooted at page 1.
///
pub mod SqlSlop.Schema {

    use SqlSlop.BTree
    use SqlSlop.Emit
    use SqlSlop.Fail
    use SqlSlop.Fail.Fail
    use SqlSlop.Pager.Pager
    use SqlSlop.Record
    use SqlSlop.Value.Value

    pub type alias Entry = {
        // "table", "index", "view" or "trigger".
        kind = String,
        name = String,
        // The table the entry belongs to (itself, for a table).
        tblName = String,
        // Root page of the b-tree; 0 for views and triggers.
        rootPage = Int32,
        // The CREATE statement; `None` for automatic indexes.
        sql = Option[String]
    }

    ///
    /// Reads every row of `sqlite_schema` in rowid order.
    ///
    pub def load(): List[Entry] \ {Pager, Fail} =
        let rows = Emit.collect(() -> BTree.tableScan(1));
        List.map(row -> {
            let (rowid, payload) = row;
            toEntry(rowid, Record.decode(payload))
        }, rows)

    ///
    /// The entries of kind "table", in rowid (creation) order.
    ///
    pub def tables(entries: List[Entry]): List[Entry] = List.filter(e -> e#kind == "table", entries)

    ///
    /// The entries of kind "index", in rowid (creation) order.
    ///
    pub def indexes(entries: List[Entry]): List[Entry] = List.filter(e -> e#kind == "index", entries)

    ///
    /// Finds the table (or view) called `name`, ignoring case as SQLite does.
    ///
    pub def findTable(name: String, entries: List[Entry]): Option[Entry] =
        List.find(e -> (e#kind == "table" or e#kind == "view") and String.toLowerCase(e#name) == String.toLowerCase(name), entries)

    def toEntry(rowid: Int64, cols: Vector[Value]): Entry \ Fail =
        if (Vector.length(cols) != 5) Fail.corrupt("sqlite_schema row ${rowid} has ${Vector.length(cols)} columns, expected 5")
        else {
            let kind = text(rowid, "type", Vector.get(0, cols));
            let name = text(rowid, "name", Vector.get(1, cols));
            let tblName = text(rowid, "tbl_name", Vector.get(2, cols));
            let rootPage = match Vector.get(3, cols) {
                case Value.Integer(p) => Int64.clampToInt32(min = 0, max = Int32.maxValue(), p)
                case Value.Null       => 0
                case other            => Fail.corrupt("sqlite_schema row ${rowid}: rootpage is ${other}")
            };
            let sql = match Vector.get(4, cols) {
                case Value.Text(s) => Some(s)
                case Value.Null    => None
                case other         => Fail.corrupt("sqlite_schema row ${rowid}: sql is ${other}")
            };
            { kind = kind, name = name, tblName = tblName, rootPage = rootPage, sql = sql }
        }

    def text(rowid: Int64, col: String, v: Value): String \ Fail = match v {
        case Value.Text(s) => s
        case other         => Fail.corrupt("sqlite_schema row ${rowid}: ${col} is ${other}, expected text")
    }

}
