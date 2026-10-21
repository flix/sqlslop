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
    use SqlSlop.Sql.Ast.Expr
    use SqlSlop.Sql.Ast.Stmt
    use SqlSlop.Sql.Parser
    use SqlSlop.Value.Value

    ///
    /// Type affinity of a column, from its declared type.
    ///
    pub enum Affinity with Eq, ToString {
        case IntegerAffinity
        case TextAffinity
        case BlobAffinity
        case RealAffinity
        case NumericAffinity
    }

    pub type alias Column = {
        name = String,
        declaredType = Option[String],
        affinity = Affinity,
        notNull = Bool,
        // COLLATE name, if any (only BINARY, the default, is supported for index seeks)
        collation = Option[String]
    }

    ///
    /// A table bound to its columns.
    ///
    pub type alias Table = {
        name = String,
        rootPage = Int32,
        columns = Vector[Column],
        // Index of the column that aliases the rowid (INTEGER PRIMARY KEY), if any.
        rowidAlias = Option[Int32],
        // Declared PRIMARY KEY columns (empty when the key is the rowid alias).
        primaryKey = List[String],
        // WITHOUT ROWID: rows live in an index b-tree keyed by the primary key
        withoutRowid = Bool
    }

    ///
    /// An index bound to its columns.
    ///
    pub type alias Index = {
        name = String,
        table = String,
        rootPage = Int32,
        unique = Bool,
        // column name and ascending flag
        columns = Vector[(String, Bool)],
        partial = Bool,
        // true when every column is ordered by the BINARY collation
        binary = Bool,
        // the collating sequence name of each column (index clause, else the column's), upper case; None = BINARY
        collations = Vector[Option[String]],
        // values after the indexed columns in each entry: 1 (the rowid) or the primary key's width
        keyWidth = Int32,
        // true for the implicit index that is a WITHOUT ROWID table itself (entries hold every column, key first)
        isTable = Bool
    }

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

    ///
    /// Parses the CREATE TABLE statement of `e` and binds its columns.
    /// Fails for WITHOUT ROWID tables, which are not supported.
    ///
    pub def tableInfo(e: Entry): Table \ Fail =
        if (e#kind != "table") Fail.fail(SqlSlop.SqlError.SqlError.Runtime("${e#name} is a ${e#kind}, not a table"))
        else match e#sql {
            case None => Fail.corrupt("table ${e#name} has no CREATE statement")
            case Some(sql) => match Parser.parseStatement(sql) {
                case Stmt.CreateTable(ct) =>
                    let columns = List.map(c -> {
                        name = c#name, declaredType = c#declaredType, affinity = affinityOf(c#declaredType),
                        notNull = c#notNull, collation = c#collation
                    }, ct#columns) |> List.toVector;
                    let aliasCol = if (ct#withoutRowid) None else rowidAlias(ct);
                    let primaryKey =
                        if (not Option.isEmpty(aliasCol)) Nil
                        else if (not List.isEmpty(ct#tablePrimaryKey)) ct#tablePrimaryKey
                        else List.filterMap(c -> if (c#primaryKey) Some(c#name) else None, ct#columns);
                    if (ct#withoutRowid and List.isEmpty(primaryKey)) Fail.corrupt("WITHOUT ROWID table ${e#name} has no PRIMARY KEY")
                    else { name = ct#name, rootPage = e#rootPage, columns = columns, rowidAlias = aliasCol, primaryKey = primaryKey, withoutRowid = ct#withoutRowid }
                case _ => Fail.corrupt("schema entry ${e#name} is not a CREATE TABLE statement")
            }
        }

    ///
    /// Parses the CREATE VIEW statement of `e`.
    ///
    pub def viewInfo(e: Entry): SqlSlop.Sql.Ast.CreateView \ Fail =
        if (e#kind != "view") Fail.fail(SqlSlop.SqlError.SqlError.Runtime("${e#name} is a ${e#kind}, not a view"))
        else match e#sql {
            case None => Fail.corrupt("view ${e#name} has no CREATE statement")
            case Some(sql) => match Parser.parseStatement(sql) {
                case Stmt.CreateView(cv) => cv
                case _ => Fail.corrupt("schema entry ${e#name} is not a CREATE VIEW statement")
            }
        }

    ///
    /// The entries of kind "table" or "view", in rowid (creation) order.
    ///
    pub def tablesAndViews(entries: List[Entry]): List[Entry] = List.filter(e -> e#kind == "table" or e#kind == "view", entries)

    ///
    /// Parses the CREATE INDEX statement of `e`, or derives the columns of an
    /// automatic index (`sqlite_autoindex_<table>_1`, no statement) from the
    /// table's PRIMARY KEY. Returns `None` for automatic indexes that cannot
    /// be derived and fails for indexes on expressions.
    ///
    pub def indexInfo(e: Entry, entries: List[Entry]): Option[Index] \ Fail =
        if (e#kind != "index") Fail.fail(SqlSlop.SqlError.SqlError.Runtime("${e#name} is a ${e#kind}, not an index"))
        else match e#sql {
            case None =>
                if (not String.endsWith(suffix = "_1", e#name)) None
                else match findTable(e#tblName, entries) {
                    case None => None
                    case Some(te) =>
                        let t = tableInfo(te);
                        if (List.isEmpty(t#primaryKey)) None
                        else Some({ name = e#name, table = t#name, rootPage = e#rootPage, unique = true,
                                    columns = List.map(c -> (c, true), t#primaryKey) |> List.toVector, partial = false,
                                    binary = List.forAll(c -> isBinary(columnCollation(c, t)), t#primaryKey),
                                    collations = List.map(c -> normalCollation(columnCollation(c, t)), t#primaryKey) |> List.toVector,
                                    keyWidth = 1, isTable = false })
                }
            case Some(sql) => match Parser.parseStatement(sql) {
                case Stmt.CreateIndex(ci) =>
                    let table = Option.map(tableInfo, findTable(ci#table, entries));
                    // `col COLLATE x` parses as a collated expression; treat it as the column with that collation
                    let plain = c -> {
                        let (ex, asc, co) = c;
                        match ex {
                            case Expr.Collate(Expr.Column(None, name), nm) => (Expr.Column(None, name), asc, Some(nm))
                            case _ => (ex, asc, co)
                        }
                    };
                    let columns = List.map(c -> {
                        let (ex, asc, _) = plain(c);
                        match ex {
                            case Expr.Column(None, name) => (name, asc)
                            case other => Fail.unsupported("index ${e#name} on expression ${SqlSlop.Sql.Ast.exprToSql(other)}")
                        }
                    }, ci#columns) |> List.toVector;
                    let binary = List.forAll(c0 -> {
                        let (ex, _, co) = plain(c0);
                        let colCo = match (ex, table) {
                            case (Expr.Column(None, name), Some(t)) => columnCollation(name, t)
                            case _ => None
                        };
                        isBinary(co) and isBinary(colCo)
                    }, ci#columns);
                    let collations = List.map(c0 -> {
                        let (ex, _, co) = plain(c0);
                        let colCo = match (ex, table) {
                            case (Expr.Column(None, name), Some(t)) => columnCollation(name, t)
                            case _ => None
                        };
                        normalCollation(match co { case Some(x) => Some(x) case None => colCo })
                    }, ci#columns) |> List.toVector;
                    let keyWidth = match table { case Some(t) if t#withoutRowid => List.length(t#primaryKey) case _ => 1 };
                    Some({ name = ci#name, table = ci#table, rootPage = e#rootPage, unique = ci#unique,
                           columns = columns, partial = not Option.isEmpty(ci#partial), binary = binary, collations = collations,
                           keyWidth = keyWidth, isTable = false })
                case _ => Fail.corrupt("schema entry ${e#name} is not a CREATE INDEX statement")
            }
        }

    ///
    /// The indexes of table `name` that seeks can use: a known collation
    /// (BINARY, NOCASE or RTRIM) on every column, not partial, all columns
    /// ascending and resolvable.
    ///
    pub def usableIndexes(name: String, entries: List[Entry]): List[Index] \ Fail =
        let lower = String.toLowerCase(name);
        let declared = indexes(entries)
            |> List.filter(e -> String.toLowerCase(e#tblName) == lower)
            |> List.filterMap(e -> indexInfo(e, entries));
        // a WITHOUT ROWID table is its own primary-key index
        let implicit = match findTable(name, entries) {
            case Some(e) if e#kind == "table" =>
                let t = tableInfo(e);
                if (t#withoutRowid) ({ name = "PRIMARY KEY", table = t#name, rootPage = t#rootPage, unique = true,
                                       columns = List.map(c -> (c, true), t#primaryKey) |> List.toVector, partial = false,
                                       binary = List.forAll(c -> isBinary(columnCollation(c, t)), t#primaryKey),
                                       collations = List.map(c -> normalCollation(columnCollation(c, t)), t#primaryKey) |> List.toVector,
                                       keyWidth = 0, isTable = true }) :: Nil
                else Nil
            case _ => Nil
        };
        List.append(implicit, declared)
            |> List.filter(i -> not i#partial and Vector.forAll(snd, i#columns)
                and Vector.forAll(c -> Option.forAll(n -> n == "NOCASE" or n == "RTRIM", c), i#collations))

    ///
    /// The collating sequence names of a table's primary-key columns.
    ///
    pub def primaryKeyCollations(t: Table): Vector[Option[String]] =
        List.map(c -> normalCollation(columnCollation(c, t)), t#primaryKey) |> List.toVector

    ///
    /// Upper-cases a collation name; BINARY (the default) becomes `None`.
    ///
    pub def normalCollation(co: Option[String]): Option[String] = match co {
        case Some(c) => if (String.toUpperCase(c) == "BINARY") None else Some(String.toUpperCase(c))
        case None    => None
    }

    def columnCollation(name: String, t: Table): Option[String] =
        Option.flatMap(i -> (Vector.get(i, t#columns))#collation, columnIndex(name, t))

    def isBinary(co: Option[String]): Bool = match co {
        case None    => true
        case Some(c) => String.toUpperCase(c) == "BINARY"
    }

    ///
    /// Finds the position of column `name` in `t`, ignoring case.
    ///
    pub def columnIndex(name: String, t: Table): Option[Int32] =
        let lower = String.toLowerCase(name);
        Vector.findIndexOf(c -> String.toLowerCase(c#name) == lower, t#columns)

    ///
    /// The type affinity SQLite assigns to a declared type (file format §3.1 rules).
    ///
    pub def affinityOf(declared: Option[String]): Affinity = match declared {
        case None => Affinity.BlobAffinity
        case Some(d) =>
            let u = String.toUpperCase(d);
            let has = sub -> String.contains(substr = sub, u);
            if (has("INT")) Affinity.IntegerAffinity
            else if (has("CHAR") or has("CLOB") or has("TEXT")) Affinity.TextAffinity
            else if (has("BLOB")) Affinity.BlobAffinity
            else if (has("REAL") or has("FLOA") or has("DOUB")) Affinity.RealAffinity
            else Affinity.NumericAffinity
    }

    ///
    /// The rowid alias: the single PRIMARY KEY column whose declared type is
    /// exactly INTEGER. An inline `PRIMARY KEY DESC` does not alias (SQLite quirk);
    /// a table-level `PRIMARY KEY (x DESC)` does.
    ///
    def rowidAlias(ct: SqlSlop.Sql.Ast.CreateTable): Option[Int32] =
        let isInteger = c -> Option.exists(t -> String.toUpperCase(t) == "INTEGER", c#declaredType);
        let inline = List.zipWithIndex(ct#columns) |> List.filter(p -> (snd(p))#primaryKey);
        match (inline, ct#tablePrimaryKey) {
            case ((i, c) :: Nil, Nil) => if (isInteger(c) and not c#primaryKeyDesc) Some(i) else None
            case (Nil, name :: Nil) =>
                let lower = String.toLowerCase(name);
                List.zipWithIndex(ct#columns)
                    |> List.find(p -> String.toLowerCase((snd(p))#name) == lower and isInteger(snd(p)))
                    |> Option.map(fst)
            case _ => None
        }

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
