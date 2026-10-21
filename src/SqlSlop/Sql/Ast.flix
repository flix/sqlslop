///
/// The abstract syntax of the supported SQL subset, plus a canonical
/// printer used by the tests and by error messages.
///
pub mod SqlSlop.Sql.Ast {

    use SqlSlop.Value
    use SqlSlop.Value.Value

    pub enum UnOp with Eq, ToString {
        case Neg
        case Pos
        case Not
    }

    pub enum BinOp with Eq, ToString {
        case Concat
        case Mul
        case Div
        case Mod
        case Add
        case Sub
        case Lt
        case Le
        case Gt
        case Ge
        case Eq
        case Ne
        case Is
        case IsNot
        case And
        case Or
    }

    pub enum Expr {
        case Lit(Value)
        // Optional table qualifier and column name.
        case Column(Option[String], String)
        // `*` or `t.*`; only valid as a result column or as the argument of count().
        case Star(Option[String])
        case Unary(UnOp, Expr)
        case Binary(BinOp, Expr, Expr)
        // negated, subject, pattern, escape
        case Like(Bool, Expr, Expr, Option[Expr])
        // negated, subject, candidates
        case In(Bool, Expr, List[Expr])
        // negated, subject, low, high
        case Between(Bool, Expr, Expr, Expr)
        // optional base, (when, then) pairs, optional else
        case Case(Option[Expr], List[(Expr, Expr)], Option[Expr])
        case Cast(Expr, String)
        // function name as written, DISTINCT flag, arguments
        case Call(String, Bool, List[Expr])
        // negated, subject, subquery producing one column
        case InSelect(Bool, Expr, Select)
        // negated, subquery
        case Exists(Bool, Select)
        // scalar subquery: first column of the first row, NULL if none
        case Scalar(Select)
        // expression with an explicit collating sequence
        case Collate(Expr, String)
        // negated, subject, pattern
        case Glob(Bool, Expr, Expr)
        // window function call: name as written, arguments, window specification
        case Window(String, List[Expr], WindowSpec)
    }

    pub enum FrameBound {
        case UnboundedPreceding
        case Preceding(Expr)
        case CurrentRow
        case Following(Expr)
        case UnboundedFollowing
    }

    ///
    /// An OVER clause: optional base window name, partitioning, ordering,
    /// and the frame (`rows` true for ROWS, false for RANGE; `explicitFrame`
    /// false when the default frame applies).
    ///
    pub type alias WindowSpec = {
        baseName = Option[String],
        partitionBy = List[Expr],
        orderBy = List[(Expr, Bool, Option[Bool])],
        rows = Bool,
        frameStart = FrameBound,
        frameEnd = FrameBound,
        explicitFrame = Bool
    }

    pub enum ResultColumn {
        // `*` or `t.*`
        case AllOf(Option[String])
        // expression, optional alias, and the expression's source text (its default name)
        case Col(Expr, Option[String], String)
    }

    ///
    /// What a FROM item refers to: a table or view by name, or a subquery.
    ///
    pub enum TableSource {
        case Named(String)
        case Derived(Select)
    }

    pub type alias TableRef = { source = TableSource, asName = Option[String] }

    pub enum JoinKind with Eq, ToString {
        case Inner
        case Left
        case Cross
        case Right
        case Full
    }

    pub enum CompoundOp with Eq, ToString {
        case Union
        case UnionAll
        case Intersect
        case Except
    }

    ///
    /// A further SELECT combined with the ones before it by a set operator.
    ///
    pub enum CompoundTerm {
        case Term(CompoundOp, Select)
    }

    ///
    /// A common table expression: name, optional column names, body.
    ///
    pub enum Cte {
        case Cte(String, List[String], Select)
    }

    // `usingCols` lists the columns of a USING clause; `natural` marks NATURAL JOIN.
    pub type alias Join = { kind = JoinKind, table = TableRef, on = Option[Expr], usingCols = List[String], natural = Bool }

    pub type alias Select = {
        distinct = Bool,
        columns = List[ResultColumn],
        source = Option[(TableRef, List[Join])],
        filter = Option[Expr],
        groupBy = List[Expr],
        having = Option[Expr],
        // expression, ascending flag, NULLS FIRST (true) / LAST (false) if given; on a compound, applies to the whole
        orderBy = List[(Expr, Bool, Option[Bool])],
        limit = Option[Expr],
        offset = Option[Expr],
        // set operations with further SELECTs, left to right
        compounds = List[CompoundTerm],
        // WITH clause: each CTE sees the ones before it
        ctes = List[Cte],
        // WINDOW clause: named window specifications
        windows = List[(String, WindowSpec)],
        // whether WITH RECURSIVE was written (recursion is detected regardless)
        withRecursive = Bool
    }

    pub type alias ColumnDef = {
        name = String,
        declaredType = Option[String],
        // inline PRIMARY KEY, and whether it said DESC (which defeats the rowid alias)
        primaryKey = Bool,
        primaryKeyDesc = Bool,
        notNull = Bool,
        // COLLATE name, if any
        collation = Option[String]
    }

    pub type alias CreateTable = {
        name = String,
        columns = List[ColumnDef],
        // columns of a table-level PRIMARY KEY (...) constraint
        tablePrimaryKey = List[String],
        withoutRowid = Bool
    }

    pub type alias CreateIndex = {
        name = String,
        table = String,
        unique = Bool,
        // indexed expression, ascending flag, COLLATE name
        columns = List[(Expr, Bool, Option[String])],
        // WHERE clause of a partial index
        partial = Option[Expr]
    }

    pub type alias CreateView = {
        name = String,
        // optional column names renaming the query's result columns
        columns = List[String],
        body = Select
    }

    pub enum Stmt {
        case Select(Select)
        case CreateTable(CreateTable)
        case CreateIndex(CreateIndex)
        case CreateView(CreateView)
    }

    ///
    /// Prints an expression fully parenthesised, so that precedence is explicit.
    ///
    pub def exprToSql(e: Expr): String = match e {
        case Expr.Lit(v)              => Value.show(v)
        case Expr.Column(None, c)     => ident(c)
        case Expr.Column(Some(t), c)  => "${ident(t)}.${ident(c)}"
        case Expr.Star(None)          => "*"
        case Expr.Star(Some(t))       => "${ident(t)}.*"
        case Expr.Unary(op, a)        => "(${unOp(op)}${exprToSql(a)})"
        case Expr.Binary(op, a, b)    => "(${exprToSql(a)} ${binOp(op)} ${exprToSql(b)})"
        case Expr.Like(neg, a, p, esc) =>
            let e2 = match esc { case Some(x) => " ESCAPE ${exprToSql(x)}" case None => "" };
            "(${exprToSql(a)} ${if (neg) "NOT " else ""}LIKE ${exprToSql(p)}${e2})"
        case Expr.In(neg, a, xs)      => "(${exprToSql(a)} ${if (neg) "NOT " else ""}IN (${exprList(xs)}))"
        case Expr.Between(neg, a, lo, hi) =>
            "(${exprToSql(a)} ${if (neg) "NOT " else ""}BETWEEN ${exprToSql(lo)} AND ${exprToSql(hi)})"
        case Expr.Case(base, whens, els) =>
            let b = match base { case Some(x) => " ${exprToSql(x)}" case None => "" };
            let ws = List.map(w -> " WHEN ${exprToSql(fst(w))} THEN ${exprToSql(snd(w))}", whens) |> List.join("");
            let el = match els { case Some(x) => " ELSE ${exprToSql(x)}" case None => "" };
            "CASE${b}${ws}${el} END"
        case Expr.Cast(a, t)          => "CAST(${exprToSql(a)} AS ${t})"
        case Expr.Call(f, d, args)    => "${f}(${if (d) "DISTINCT " else ""}${exprList(args)})"
        case Expr.InSelect(neg, a, q) => "(${exprToSql(a)} ${if (neg) "NOT " else ""}IN (${selectToSql(q)}))"
        case Expr.Exists(neg, q)      => "${if (neg) "NOT " else ""}EXISTS (${selectToSql(q)})"
        case Expr.Scalar(q)           => "(${selectToSql(q)})"
        case Expr.Collate(a, c)       => "(${exprToSql(a)} COLLATE ${c})"
        case Expr.Glob(neg, a, p)     => "(${exprToSql(a)} ${if (neg) "NOT " else ""}GLOB ${exprToSql(p)})"
        case Expr.Window(f, args, w)  => "${f}(${exprList(args)}) OVER (${windowSpecToSql(w)})"
    }

    pub def windowSpecToSql(w: WindowSpec): String =
        let base = match w#baseName { case Some(b) => ident(b) :: Nil case None => Nil };
        let part = if (List.isEmpty(w#partitionBy)) Nil else ("PARTITION BY ${exprList(w#partitionBy)}") :: Nil;
        let order = if (List.isEmpty(w#orderBy)) Nil else ("ORDER BY " + orderTermsToSql(w#orderBy)) :: Nil;
        let frame = if (not w#explicitFrame) Nil else
            ("${if (w#rows) "ROWS" else "RANGE"} BETWEEN ${frameBoundToSql(w#frameStart)} AND ${frameBoundToSql(w#frameEnd)}") :: Nil;
        String.intercalate(" ", List.append(base, List.append(part, List.append(order, frame))))

    def frameBoundToSql(b: FrameBound): String = match b {
        case FrameBound.UnboundedPreceding => "UNBOUNDED PRECEDING"
        case FrameBound.Preceding(e)       => "${exprToSql(e)} PRECEDING"
        case FrameBound.CurrentRow         => "CURRENT ROW"
        case FrameBound.Following(e)       => "${exprToSql(e)} FOLLOWING"
        case FrameBound.UnboundedFollowing => "UNBOUNDED FOLLOWING"
    }

    def orderTermsToSql(terms: List[(Expr, Bool, Option[Bool])]): String =
        List.map(o -> {
            let (e, asc, nulls) = o;
            let nullsText = match nulls { case Some(true) => " NULLS FIRST" case Some(false) => " NULLS LAST" case None => "" };
            "${exprToSql(e)} ${if (asc) "ASC" else "DESC"}${nullsText}"
        }, terms) |> List.join(", ")

    ///
    /// Returns `true` if `name` (any case) is an aggregate function.
    ///
    pub def isAggregateName(name: String): Bool =
        List.memberOf(String.toLowerCase(name), "count" :: "sum" :: "total" :: "avg" :: "min" :: "max" :: "group_concat" :: Nil)

    ///
    /// Returns `true` if the expression contains an aggregate call. `min`
    /// and `max` count only with one argument (otherwise they are scalar).
    ///
    pub def containsAggregate(e: Expr): Bool = match e {
        case Expr.Lit(_)                 => false
        case Expr.Column(_, _)           => false
        case Expr.Star(_)                => false
        case Expr.Unary(_, a)            => containsAggregate(a)
        case Expr.Binary(_, a, b)        => containsAggregate(a) or containsAggregate(b)
        case Expr.Like(_, a, p, esc)     => containsAggregate(a) or containsAggregate(p) or Option.exists(containsAggregate, esc)
        case Expr.In(_, a, xs)           => containsAggregate(a) or List.exists(containsAggregate, xs)
        case Expr.Between(_, a, lo, hi)  => containsAggregate(a) or containsAggregate(lo) or containsAggregate(hi)
        case Expr.Case(b, ws, els)       => Option.exists(containsAggregate, b) or List.exists(w -> containsAggregate(fst(w)) or containsAggregate(snd(w)), ws) or Option.exists(containsAggregate, els)
        case Expr.Cast(a, _)             => containsAggregate(a)
        case Expr.Call(f, _, args)       => isAggregateCall(f, args) or List.exists(containsAggregate, args)
        case Expr.InSelect(_, a, _)      => containsAggregate(a)
        case Expr.Exists(_, _)           => false
        case Expr.Scalar(_)              => false
        case Expr.Collate(a, _)          => containsAggregate(a)
        case Expr.Glob(_, a, p)          => containsAggregate(a) or containsAggregate(p)
        case Expr.Window(_, args, _)     => List.exists(containsAggregate, args)
    }

    ///
    /// Returns `true` if the expression contains a window function call.
    ///
    pub def containsWindow(e: Expr): Bool = match e {
        case Expr.Window(_, _, _)        => true
        case Expr.Unary(_, a)            => containsWindow(a)
        case Expr.Binary(_, a, b)        => containsWindow(a) or containsWindow(b)
        case Expr.Like(_, a, p, esc)     => containsWindow(a) or containsWindow(p) or Option.exists(containsWindow, esc)
        case Expr.In(_, a, xs)           => containsWindow(a) or List.exists(containsWindow, xs)
        case Expr.Between(_, a, lo, hi)  => containsWindow(a) or containsWindow(lo) or containsWindow(hi)
        case Expr.Case(b, ws, els)       => Option.exists(containsWindow, b) or List.exists(w -> containsWindow(fst(w)) or containsWindow(snd(w)), ws) or Option.exists(containsWindow, els)
        case Expr.Cast(a, _)             => containsWindow(a)
        case Expr.Call(_, _, args)       => List.exists(containsWindow, args)
        case Expr.Collate(a, _)          => containsWindow(a)
        case Expr.Glob(_, a, p)          => containsWindow(a) or containsWindow(p)
        case _                           => false
    }

    ///
    /// Functions that exist only as window functions.
    ///
    pub def isWindowOnly(name: String): Bool =
        List.memberOf(String.toLowerCase(name), "row_number" :: "rank" :: "dense_rank" :: "percent_rank" :: "cume_dist" :: "ntile" :: "lag" :: "lead" :: "first_value" :: "last_value" :: "nth_value" :: Nil)

    ///
    /// `min(x)`/`max(x)` with one argument aggregate; with more they are scalar.
    ///
    pub def isAggregateCall(f: String, args: List[Expr]): Bool =
        let lower = String.toLowerCase(f);
        if (lower == "min" or lower == "max") List.length(args) == 1 else isAggregateName(lower)

    ///
    /// Prints a SELECT statement in canonical form.
    ///
    pub def selectToSql(s: Select): String =
        let cols = List.map(c -> match c {
            case ResultColumn.AllOf(None)    => "*"
            case ResultColumn.AllOf(Some(t)) => "${ident(t)}.*"
            case ResultColumn.Col(e, None, _)   => exprToSql(e)
            case ResultColumn.Col(e, Some(a), _) => "${exprToSql(e)} AS ${ident(a)}"
        }, s#columns) |> List.join(", ");
        let source = match s#source {
            case None => ""
            case Some((t, joins)) =>
                let js = List.map(j -> {
                    let kind = match j#kind {
                        case JoinKind.Inner => "JOIN"
                        case JoinKind.Left  => "LEFT JOIN"
                        case JoinKind.Cross => "CROSS JOIN"
                        case JoinKind.Right => "RIGHT JOIN"
                        case JoinKind.Full  => "FULL JOIN"
                    };
                    let natural = if (j#natural) "NATURAL " else "";
                    let on = match j#on { case Some(e) => " ON ${exprToSql(e)}" case None => "" };
                    let using = if (List.isEmpty(j#usingCols)) "" else " USING (${List.map(ident, j#usingCols) |> List.join(", ")})";
                    " ${natural}${kind} ${tableRef(j#table)}${on}${using}"
                }, joins) |> List.join("");
                " FROM ${tableRef(t)}${js}"
        };
        let filter = match s#filter { case Some(e) => " WHERE ${exprToSql(e)}" case None => "" };
        let group = if (List.isEmpty(s#groupBy)) "" else " GROUP BY ${exprList(s#groupBy)}";
        let having = match s#having { case Some(e) => " HAVING ${exprToSql(e)}" case None => "" };
        let windows = if (List.isEmpty(s#windows)) "" else
            " WINDOW " + (List.map(w -> "${ident(fst(w))} AS (${windowSpecToSql(snd(w))})", s#windows) |> List.join(", "));
        let order = if (List.isEmpty(s#orderBy)) "" else " ORDER BY " + orderTermsToSql(s#orderBy);
        let limit = match s#limit { case Some(e) => " LIMIT ${exprToSql(e)}" case None => "" };
        let offset = match s#offset { case Some(e) => " OFFSET ${exprToSql(e)}" case None => "" };
        let compounds = List.map(t -> match t {
            case CompoundTerm.Term(op, q) =>
                let word = match op {
                    case CompoundOp.Union     => "UNION"
                    case CompoundOp.UnionAll  => "UNION ALL"
                    case CompoundOp.Intersect => "INTERSECT"
                    case CompoundOp.Except    => "EXCEPT"
                };
                " ${word} ${selectToSql(q)}"
        }, s#compounds) |> List.join("");
        let ctes = if (List.isEmpty(s#ctes)) "" else
            "WITH ${if (s#withRecursive) "RECURSIVE " else ""}" + (List.map(c -> match c {
                case Cte.Cte(name, columns, body) =>
                    let cs = if (List.isEmpty(columns)) "" else " (${List.map(ident, columns) |> List.join(", ")})";
                    "${ident(name)}${cs} AS (${selectToSql(body)})"
            }, s#ctes) |> List.join(", ")) + " ";
        "${ctes}SELECT ${if (s#distinct) "DISTINCT " else ""}${cols}${source}${filter}${group}${having}${windows}${compounds}${order}${limit}${offset}"

    ///
    /// Returns `true` if a FROM clause of `s`, its derived tables or its
    /// compound terms names table `name` (ignoring case). Subqueries in
    /// expressions are not searched.
    ///
    pub def referencesTable(s: Select, name: String): Bool =
        let lower = String.toLowerCase(name);
        let refTable = t -> match t#source {
            case TableSource.Named(n)  => String.toLowerCase(n) == lower
            case TableSource.Derived(q) => referencesTable(q, name)
        };
        let inFrom = match s#source {
            case None => false
            case Some((t, joins)) => refTable(t) or List.exists(j -> refTable(j#table), joins)
        };
        inFrom or List.exists(c -> match c { case CompoundTerm.Term(_, q) => referencesTable(q, name) }, s#compounds)

    ///
    /// Prints a CREATE TABLE statement in canonical form (constraints other
    /// than PRIMARY KEY and NOT NULL are not kept and so not printed).
    ///
    pub def createTableToSql(t: CreateTable): String =
        let cols = List.map(c -> {
            let ty = match c#declaredType { case Some(d) => " ${d}" case None => "" };
            let pk = if (c#primaryKey) (if (c#primaryKeyDesc) " PRIMARY KEY DESC" else " PRIMARY KEY") else "";
            let nn = if (c#notNull) " NOT NULL" else "";
            let co = match c#collation { case Some(x) => " COLLATE ${x}" case None => "" };
            "${ident(c#name)}${ty}${pk}${nn}${co}"
        }, t#columns);
        let tpk = if (List.isEmpty(t#tablePrimaryKey)) Nil else ("PRIMARY KEY (${List.map(ident, t#tablePrimaryKey) |> List.join(", ")})") :: Nil;
        let wr = if (t#withoutRowid) " WITHOUT ROWID" else "";
        "CREATE TABLE ${ident(t#name)} (${List.join(", ", List.append(cols, tpk))})${wr}"

    ///
    /// Prints a CREATE INDEX statement in canonical form.
    ///
    pub def createIndexToSql(x: CreateIndex): String =
        let cols = List.map(c -> {
            let (e, asc, co) = c;
            let col = match co { case Some(n) => " COLLATE ${n}" case None => "" };
            "${exprToSql(e)}${col} ${if (asc) "ASC" else "DESC"}"
        }, x#columns) |> List.join(", ");
        let partial = match x#partial { case Some(e) => " WHERE ${exprToSql(e)}" case None => "" };
        "CREATE ${if (x#unique) "UNIQUE " else ""}INDEX ${ident(x#name)} ON ${ident(x#table)} (${cols})${partial}"

    ///
    /// Prints a CREATE VIEW statement in canonical form.
    ///
    pub def createViewToSql(v: CreateView): String =
        let cols = if (List.isEmpty(v#columns)) "" else " (${List.map(ident, v#columns) |> List.join(", ")})";
        "CREATE VIEW ${ident(v#name)}${cols} AS ${selectToSql(v#body)}"

    pub def stmtToSql(s: Stmt): String = match s {
        case Stmt.Select(q)      => selectToSql(q)
        case Stmt.CreateTable(t) => createTableToSql(t)
        case Stmt.CreateIndex(x) => createIndexToSql(x)
        case Stmt.CreateView(v)  => createViewToSql(v)
    }

    ///
    /// Quotes an identifier when it is not a plain word.
    ///
    pub def ident(s: String): String =
        let plain = not String.isEmpty(s)
            and List.forAll(c -> Char.isLetterOrDigit(c) or c == '_', String.toList(s))
            and not Char.isDigit(String.charAt(0, s))
            and not SqlSlop.Sql.isReserved(s);
        if (plain) s else "\"${String.replace(src = "\"", dst = "\"\"", s)}\""

    def tableRef(t: TableRef): String =
        let base = match t#source {
            case TableSource.Named(n)  => ident(n)
            case TableSource.Derived(q) => "(${selectToSql(q)})"
        };
        match t#asName {
            case Some(a) => "${base} AS ${ident(a)}"
            case None    => base
        }

    def exprList(xs: List[Expr]): String = List.map(exprToSql, xs) |> List.join(", ")

    def unOp(op: UnOp): String = match op {
        case UnOp.Neg => "-"
        case UnOp.Pos => "+"
        case UnOp.Not => "NOT "
    }

    def binOp(op: BinOp): String = match op {
        case BinOp.Concat => "||"
        case BinOp.Mul    => "*"
        case BinOp.Div    => "/"
        case BinOp.Mod    => "%"
        case BinOp.Add    => "+"
        case BinOp.Sub    => "-"
        case BinOp.Lt     => "<"
        case BinOp.Le     => "<="
        case BinOp.Gt     => ">"
        case BinOp.Ge     => ">="
        case BinOp.Eq     => "="
        case BinOp.Ne     => "!="
        case BinOp.Is     => "IS"
        case BinOp.IsNot  => "IS NOT"
        case BinOp.And    => "AND"
        case BinOp.Or     => "OR"
    }

}
