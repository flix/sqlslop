///
/// Binding and planning: resolves the names in a parsed `SELECT` against
/// the schema and chooses the physical operators `Exec` will run.
///
/// Rows are vectors of slots. A table contributes its columns (the rowid
/// in its INTEGER PRIMARY KEY column, if any) followed by its rowid; joined
/// tables are laid out one after another. An aggregate step appends one
/// slot per aggregate call after the input row.
///
pub mod SqlSlop.Plan {

    use SqlSlop.Fail
    use SqlSlop.Fail.Fail
    use SqlSlop.Schema
    use SqlSlop.Schema.Affinity
    use SqlSlop.Schema.Entry
    use SqlSlop.Schema.Index
    use SqlSlop.Schema.Table
    use SqlSlop.SqlError.SqlError
    use SqlSlop.Sql.Ast
    use SqlSlop.Sql.Ast.BinOp
    use SqlSlop.Sql.Ast.Expr
    use SqlSlop.Sql.Ast.JoinKind
    use SqlSlop.Sql.Ast.ResultColumn
    use SqlSlop.Sql.Ast.Select
    use SqlSlop.Sql.Ast.TableSource
    use SqlSlop.Sql.Ast.UnOp
    use SqlSlop.Value.Value

    ///
    /// Physical operators. Rows flow bottom-up through `Emit`.
    ///
    pub enum Plan {
        // One row with no columns (SELECT without FROM).
        case Single
        // Rows of a relation reached through an access path (expressions over an empty row).
        case Scan(Relation, Access)
        case Filter(Plan, BExpr)
        // left input, right relation, join kind, ON predicate over the combined row,
        // and the access path into the right relation (expressions over the left row).
        case NestedLoop(Plan, Relation, JoinKind, Option[BExpr], Access)
        // input, input width, group keys, aggregates; output = representative row ++ aggregate values
        case Aggregate(Plan, Int32, List[BExpr], List[AggSpec])
        // keys with ascending flags
        case Sort(Plan, List[(BExpr, Bool)])
        case Project(Plan, List[BExpr])
        case Distinct(Plan)
        // limit, offset
        case Limit(Plan, Option[BExpr], Option[BExpr])
    }

    ///
    /// A source of rows in FROM: a base table, or a planned subquery (a
    /// derived table or a view) with the width of its rows.
    ///
    pub enum Relation {
        case Base(Table)
        case Derived(Plan, Int32)
    }

    ///
    /// How the rows of a table are reached.
    ///
    pub enum Access {
        // every row, in rowid order
        case Full
        // the single row with this rowid
        case Rowid(BExpr)
        // index, equality values for a prefix of its columns, then optional
        // lower and upper bounds (value, inclusive) on the next column
        case IndexRange(Index, List[BExpr], Option[(BExpr, Bool)], Option[(BExpr, Bool)])
    }

    ///
    /// A bound expression: column references are slots in the current row.
    ///
    pub enum BExpr {
        case Lit(Value)
        // slot, affinity of the column
        case Col(Int32, Affinity)
        case Unary(UnOp, BExpr)
        case Binary(BinOp, BExpr, BExpr)
        case Like(Bool, BExpr, BExpr, Option[BExpr])
        case In(Bool, BExpr, List[BExpr])
        case Between(Bool, BExpr, BExpr, BExpr)
        case Case(Option[BExpr], List[(BExpr, BExpr)], Option[BExpr])
        case Cast(BExpr, Affinity)
        case Call(String, List[BExpr])
    }

    ///
    /// An aggregate call: lower-case name, argument (`None` for `count(*)`),
    /// DISTINCT flag, and the separator expression of `group_concat`.
    ///
    pub type alias AggSpec = { name = String, arg = Option[BExpr], distinct = Bool, separator = Option[BExpr] }

    // plan, result column names, and each result column's affinity (for use as a derived table)
    pub type alias Query = { plan = Plan, columns = Vector[String], affinities = Vector[Affinity] }

    ///
    /// One FROM item while binding: its name (for qualifiers), columns with
    /// affinities, slot range, rowid slot (base tables only), usable indexes,
    /// the relation to read, and the names hidden from `*` and unqualified
    /// lookup because a USING/NATURAL join folded them into the left side.
    ///
    type alias TableScope = {
        tableName = String, asName = Option[String], columns = Vector[(String, Affinity)],
        offset = Int32, width = Int32, rowidSlot = Option[Int32], indexes = List[Index],
        relation = Relation, hidden = List[String]
    }

    type alias Scope = { tables = List[TableScope], width = Int32 }

    ///
    /// Binds and plans `s` against the schema entries.
    ///
    pub def plan(s: Select, entries: List[Entry]): Query \ Fail = region rc {
        // FROM: tables and their slot ranges
        let (scope, firstTable, joinScopes) = match s#source {
            case None => (emptyScope(), None, Nil)
            case Some((t, joins)) =>
                let first = tableScope(t, 0, entries);
                let (joined, _) = List.foldLeft((acc, j) -> {
                    let (scopes, soFar) = acc;
                    let sc0 = tableScope(j#table, soFar#width, entries);
                    // columns shared through USING / NATURAL are hidden on the right side
                    let shared =
                        if (j#natural) Vector.toList(Vector.map(fst, sc0#columns)) |> List.filter(n -> not Option.isEmpty(findLeftmost(n, soFar)))
                        else j#usingCols;
                    let sc = { tableName = sc0#tableName, asName = sc0#asName, columns = sc0#columns, offset = sc0#offset, width = sc0#width,
                               rowidSlot = sc0#rowidSlot, indexes = sc0#indexes, relation = sc0#relation, hidden = List.map(String.toLowerCase, shared) };
                    let next = { tables = List.append(soFar#tables, sc :: Nil), width = soFar#width + sc#width };
                    (List.append(scopes, (j, sc, shared) :: Nil), next)
                }, (Nil, { tables = first :: Nil, width = first#width }), joins);
                let all = first :: List.map(x -> { let (_, sc, _) = x; sc }, joined);
                ({ tables = all, width = List.foldLeft((w, sc) -> w + sc#width, 0, all) }, Some(first), joined)
        };
        // WHERE, split into conjuncts and placed as early as possible
        let filter = Option.map(e -> bindExpr(e, scope, None), s#filter);
        let conjs = Option.map(conjuncts, filter) |> Option.getWithDefault(Nil);
        let source = match firstTable {
            case None => Plan.Single
            case Some(first) =>
                let mine = List.filter(c -> maxSlot(c) < first#width, conjs);
                withFilter(Plan.Scan(first#relation, chooseAccess(first, mine)), mine)
        };
        let joined = List.foldLeft((acc, js) -> {
            let (plan0, scopeSoFar) = acc;
            let (j, sc, shared) = js;
            let scopeHere = { tables = List.append(scopeSoFar#tables, sc :: Nil), width = scopeSoFar#width + sc#width };
            // USING / NATURAL: equalities between the leftmost column of that name and the right one
            let usingConjs = List.map(name -> match (findLeftmost(name, scopeSoFar), columnSlot(name, sc)) {
                case (Some((ls, la)), Some((rs, ra))) => BExpr.Binary(BinOp.Eq, BExpr.Col(ls, la), BExpr.Col(rs, ra))
                case _ => Fail.fail(SqlError.Runtime("cannot join using column ${name} - column not present in both tables"))
            }, shared);
            let on = Option.map(e -> bindExpr(e, scopeHere, None), j#on);
            let off = sc#offset;
            let mine = List.filter(c -> maxSlot(c) >= off and maxSlot(c) < off + sc#width, conjs);
            let onConjs = List.append(Option.map(conjuncts, on) |> Option.getWithDefault(Nil), usingConjs);
            let plan1 = match j#kind {
                case JoinKind.Left =>
                    withFilter(Plan.NestedLoop(plan0, sc#relation, JoinKind.Left, conjoin(onConjs), chooseAccess(sc, onConjs)), mine)
                case kind =>
                    let all = List.append(onConjs, mine);
                    Plan.NestedLoop(plan0, sc#relation, kind, conjoin(all), chooseAccess(sc, all))
            };
            (plan1, scopeHere)
        }, (source, { tables = Option.toList(firstTable), width = Option.map(f -> f#width, firstTable) |> Option.getWithDefault(0) }), joinScopes);
        let (filtered, _) = joined;
        // conjuncts that reference no table at all (e.g. WHERE 0) when there is no FROM
        let filtered1 = match firstTable {
            case None => withFilter(filtered, conjs)
            case Some(_) => filtered
        };
        // aggregation?
        let aggMode = not List.isEmpty(s#groupBy) or not Option.isEmpty(s#having)
            or List.exists(c -> match c { case ResultColumn.Col(e, _, _) => Ast.containsAggregate(e) case _ => false }, s#columns)
            or List.exists(o -> Ast.containsAggregate(fst(o)), s#orderBy);
        let aggs = if (aggMode) Some(MutList.empty(rc)) else None;
        let (projection, names) = bindResultColumns(s#columns, scope, aggs);
        let aliases = List.zip(s#columns, projection) |> List.filterMap(p -> match fst(p) {
            case ResultColumn.Col(_, Some(a), _) => Some((String.toLowerCase(a), snd(p)))
            case _ => None
        });
        let aggregated =
            if (aggMode) {
                let keys = List.map(e -> bindKey(e, scope, aliases, projection), s#groupBy);
                let having = Option.map(e -> bindWithAliases(e, scope, aggs, aliases, false), s#having);
                let specs = match aggs { case Some(l) => List.map(snd, MutList.toList(l)) case None => Nil };
                let aggPlan = Plan.Aggregate(filtered1, scope#width, keys, specs);
                match having { case Some(h) => Plan.Filter(aggPlan, h) case None => aggPlan }
            } else filtered1;
        let orderBy = List.map(o -> (bindOrderKey(fst(o), scope, aggs, aliases, projection), snd(o)), s#orderBy);
        // aggregates first seen in ORDER BY must be included in the aggregate step: rebuild specs
        let aggregated1 = match (aggregated, aggs) {
            case (Plan.Aggregate(child, w, keys, _), Some(l)) => Plan.Aggregate(child, w, keys, List.map(snd, MutList.toList(l)))
            case (Plan.Filter(Plan.Aggregate(child, w, keys, _), h), Some(l)) => Plan.Filter(Plan.Aggregate(child, w, keys, List.map(snd, MutList.toList(l))), h)
            case (p, _) => p
        };
        let limit = Option.map(e -> bindExpr(e, emptyScope(), None), s#limit);
        let offset = Option.map(e -> bindExpr(e, emptyScope(), None), s#offset);
        let sorted = if (List.isEmpty(orderBy)) aggregated1 else Plan.Sort(aggregated1, orderBy);
        let projected = Plan.Project(sorted, projection);
        let distinct = if (s#distinct) Plan.Distinct(projected) else projected;
        let limited = if (Option.isEmpty(limit) and Option.isEmpty(offset)) distinct else Plan.Limit(distinct, limit, offset);
        { plan = limited, columns = List.toVector(names), affinities = List.toVector(List.map(exprAffinity, projection)) }
    }

    def emptyScope(): Scope = { tables = Nil, width = 0 }

    ///
    /// The affinity an expression carries into comparisons and derived tables.
    ///
    pub def exprAffinity(e: BExpr): Affinity = match e {
        case BExpr.Col(_, aff)  => aff
        case BExpr.Cast(_, aff) => aff
        case _                  => Affinity.BlobAffinity
    }

    ///
    /// Builds the scope of one FROM item: a base table, a view (planned like
    /// a derived table), or a parenthesised SELECT.
    ///
    def tableScope(t: Ast.TableRef, offset: Int32, entries: List[Entry]): TableScope \ Fail = match t#source {
        case TableSource.Derived(q) => derivedScope("", t#asName, plan(q, entries), Nil, offset)
        case TableSource.Named(name) => match Schema.findTable(name, entries) {
            case None => Fail.fail(SqlError.Runtime("no such table: ${name}"))
            case Some(e) =>
                if (e#kind == "view") {
                    let cv = Schema.viewInfo(e);
                    derivedScope(cv#name, t#asName, plan(cv#body, entries), cv#columns, offset)
                } else {
                    let table = Schema.tableInfo(e);
                    let n = Vector.length(table#columns);
                    { tableName = table#name, asName = t#asName, columns = Vector.map(c -> (c#name, c#affinity), table#columns),
                      offset = offset, width = n + 1, rowidSlot = Some(offset + Option.getWithDefault(n, table#rowidAlias)),
                      indexes = Schema.usableIndexes(table#name, entries), relation = Relation.Base(table), hidden = Nil }
                }
        }
    }

    def derivedScope(name: String, asName: Option[String], q: Query, renames: List[String], offset: Int32): TableScope \ Fail =
        let n = Vector.length(q#columns);
        let names =
            if (List.isEmpty(renames)) q#columns
            else if (List.length(renames) == n) List.toVector(renames)
            else Fail.fail(SqlError.Runtime("expected ${n} columns for ${name} but got ${List.length(renames)}"));
        { tableName = name, asName = asName, columns = Vector.zip(names, q#affinities), offset = offset, width = n,
          rowidSlot = None, indexes = Nil, relation = Relation.Derived(q#plan, n), hidden = Nil }

    ///
    /// The slot and affinity of column `name` in one scope (hidden columns included).
    ///
    def columnSlot(name: String, sc: TableScope): Option[(Int32, Affinity)] =
        let lower = String.toLowerCase(name);
        Vector.findIndexOf(c -> String.toLowerCase(fst(c)) == lower, sc#columns)
            |> Option.map(i -> (sc#offset + i, snd(Vector.get(i, sc#columns))))

    ///
    /// The leftmost visible (not hidden) column called `name` across the scope.
    ///
    def findLeftmost(name: String, scope: Scope): Option[(Int32, Affinity)] =
        let lower = String.toLowerCase(name);
        List.findMap(sc -> if (List.memberOf(lower, sc#hidden)) None else columnSlot(name, sc), scope#tables)

    ///
    /// Picks the access path for a table given the conjuncts that can be
    /// evaluated once its row is available: a rowid equality first, then the
    /// index with the longest equality prefix (plus a range on the next
    /// column), else a full scan. Expressions used as keys may only read
    /// slots of tables to the left.
    ///
    def chooseAccess(sc: TableScope, conjs: List[BExpr]): Access = match sc#rowidSlot {
        case None => Access.Full
        case Some(rowidSlot) => match List.findMap(c -> rowidEquality(c, rowidSlot, sc#offset), conjs) {
            case Some(key) => Access.Rowid(key)
            case None =>
                let candidates = List.filterMap(ix -> indexAccess(sc, ix, conjs), sc#indexes);
                match List.sortWith((a, b) -> Order.compare(snd(b), snd(a)), candidates) {
                    case (access, _) :: _ => access
                    case Nil => Access.Full
                }
        }
    }

    ///
    /// The access path through `ix`, with its score (equality columns, range), if usable.
    ///
    def indexAccess(sc: TableScope, ix: Index, conjs: List[BExpr]): Option[(Access, (Int32, Int32))] =
        let slots = Vector.toList(Vector.map(c -> Option.map(fst, columnSlot(fst(c), sc)), ix#columns));
        if (List.exists(Option.isEmpty, slots)) None
        else {
            let outer = e -> maxSlot(e) < sc#offset;
            def equalityOn(slot) = List.findMap(c -> match c {
                case BExpr.Binary(BinOp.Eq, BExpr.Col(s, _), e) if s == slot and outer(e) => Some(e)
                case BExpr.Binary(BinOp.Eq, e, BExpr.Col(s, _)) if s == slot and outer(e) => Some(e)
                case _ => None
            }, conjs);
            def prefix(rest, acc) = match rest {
                case Some(slot) :: more => match equalityOn(slot) {
                    case Some(e) => prefix(more, e :: acc)
                    case None    => (List.reverse(acc), Some(slot))
                }
                case _ => (List.reverse(acc), None)
            };
            let (eqs, next) = prefix(slots, Nil);
            let (lower, upper) = match next {
                case None => (None, None)
                case Some(slot) => rangeOn(slot, conjs, outer)
            };
            let hasRange = not Option.isEmpty(lower) or not Option.isEmpty(upper);
            if (List.isEmpty(eqs) and not hasRange) None
            else Some((Access.IndexRange(ix, eqs, lower, upper), (List.length(eqs), if (hasRange) 1 else 0)))
        }

    ///
    /// Lower and upper bounds on `slot` from `<`, `<=`, `>`, `>=` and BETWEEN conjuncts.
    ///
    def rangeOn(slot: Int32, conjs: List[BExpr], outer: BExpr -> Bool): (Option[(BExpr, Bool)], Option[(BExpr, Bool)]) =
        List.foldLeft((acc, c) -> {
            let (lo, hi) = acc;
            match c {
                case BExpr.Binary(BinOp.Gt, BExpr.Col(s, _), e) if s == slot and outer(e) => (Some((e, false)), hi)
                case BExpr.Binary(BinOp.Ge, BExpr.Col(s, _), e) if s == slot and outer(e) => (Some((e, true)), hi)
                case BExpr.Binary(BinOp.Lt, BExpr.Col(s, _), e) if s == slot and outer(e) => (lo, Some((e, false)))
                case BExpr.Binary(BinOp.Le, BExpr.Col(s, _), e) if s == slot and outer(e) => (lo, Some((e, true)))
                case BExpr.Binary(BinOp.Lt, e, BExpr.Col(s, _)) if s == slot and outer(e) => (Some((e, false)), hi)
                case BExpr.Binary(BinOp.Le, e, BExpr.Col(s, _)) if s == slot and outer(e) => (Some((e, true)), hi)
                case BExpr.Binary(BinOp.Gt, e, BExpr.Col(s, _)) if s == slot and outer(e) => (lo, Some((e, false)))
                case BExpr.Binary(BinOp.Ge, e, BExpr.Col(s, _)) if s == slot and outer(e) => (lo, Some((e, true)))
                case BExpr.Between(false, BExpr.Col(s, _), l, h) if s == slot and outer(l) and outer(h) => (Some((l, true)), Some((h, true)))
                case _ => acc
            }
        }, (None, None), conjs)

    ///
    /// Renders the plan tree, one operator per line, innermost input first,
    /// in the spirit of EXPLAIN QUERY PLAN.
    ///
    pub def explain(q: Query): String =
        def lines(p, depth) = {
            let pad = String.repeat(2 * depth, " ");
            match p {
                case Plan.Single => "${pad}SINGLE ROW" :: Nil
                case Plan.Scan(Relation.Derived(sub, _), _) => List.append(lines(sub, depth + 1), "${pad}SCAN SUBQUERY" :: Nil)
                case Plan.Scan(rel, a) => "${pad}${describeAccess(rel, a)}" :: Nil
                case Plan.Filter(c, _) => List.append(lines(c, depth + 1), "${pad}FILTER" :: Nil)
                case Plan.NestedLoop(c, Relation.Derived(sub, _), kind, _, _) =>
                    List.append(lines(c, depth + 1), List.append(lines(sub, depth + 1), "${pad}${kindName(kind)} JOIN SCAN SUBQUERY" :: Nil))
                case Plan.NestedLoop(c, rel, kind, _, a) =>
                    List.append(lines(c, depth + 1), "${pad}${kindName(kind)} JOIN ${describeAccess(rel, a)}" :: Nil)
                case Plan.Aggregate(c, _, keys, specs) =>
                    List.append(lines(c, depth + 1), "${pad}AGGREGATE ${List.length(specs)} functions GROUP BY ${List.length(keys)} keys" :: Nil)
                case Plan.Sort(c, keys) => List.append(lines(c, depth + 1), "${pad}SORT BY ${List.length(keys)} keys" :: Nil)
                case Plan.Project(c, es) => List.append(lines(c, depth + 1), "${pad}PROJECT ${List.length(es)} columns" :: Nil)
                case Plan.Distinct(c) => List.append(lines(c, depth + 1), "${pad}DISTINCT" :: Nil)
                case Plan.Limit(c, _, _) => List.append(lines(c, depth + 1), "${pad}LIMIT" :: Nil)
            }
        };
        String.unlines(lines(q#plan, 0))

    def kindName(k: JoinKind): String = match k {
        case JoinKind.Inner => "INNER"
        case JoinKind.Left  => "LEFT"
        case JoinKind.Cross => "CROSS"
    }

    def describeAccess(rel: Relation, a: Access): String = match (rel, a) {
        case (Relation.Derived(_, _), _) => "SCAN SUBQUERY"
        case (Relation.Base(t), Access.Full) => "SCAN ${t#name}"
        case (Relation.Base(t), Access.Rowid(_)) => "SEARCH ${t#name} USING INTEGER PRIMARY KEY (rowid=?)"
        case (Relation.Base(t), Access.IndexRange(ix, eqs, lo, hi)) =>
            let names = Vector.toList(Vector.map(fst, ix#columns));
            let eqTerms = List.map(n -> "${n}=?", List.take(List.length(eqs), names));
            let next = Option.getWithDefault("?", List.nth(List.length(eqs), names));
            let loTerm = match lo { case Some((_, inc)) => ("${next}>${if (inc) "=" else ""}?") :: Nil case None => Nil };
            let hiTerm = match hi { case Some((_, inc)) => ("${next}<${if (inc) "=" else ""}?") :: Nil case None => Nil };
            "SEARCH ${t#name} USING INDEX ${ix#name} (${String.intercalate(" AND ", List.append(eqTerms, List.append(loTerm, hiTerm)))})"
    }

    def withFilter(p: Plan, conjs: List[BExpr]): Plan = match conjoin(conjs) {
        case Some(e) => Plan.Filter(p, e)
        case None    => p
    }

    def conjoin(conjs: List[BExpr]): Option[BExpr] = match conjs {
        case Nil => None
        case c :: rest => Some(List.foldLeft((acc, x) -> BExpr.Binary(BinOp.And, acc, x), c, rest))
    }

    def conjuncts(e: BExpr): List[BExpr] = match e {
        case BExpr.Binary(BinOp.And, a, b) => List.append(conjuncts(a), conjuncts(b))
        case _ => e :: Nil
    }

    ///
    /// The highest slot an expression reads, or -1 if it reads none.
    ///
    pub def maxSlot(e: BExpr): Int32 = match e {
        case BExpr.Lit(_)             => -1
        case BExpr.Col(i, _)          => i
        case BExpr.Unary(_, a)        => maxSlot(a)
        case BExpr.Binary(_, a, b)    => Int32.max(maxSlot(a), maxSlot(b))
        case BExpr.Like(_, a, p, esc) => Int32.max(Int32.max(maxSlot(a), maxSlot(p)), Option.map(maxSlot, esc) |> Option.getWithDefault(-1))
        case BExpr.In(_, a, xs)       => List.foldLeft((m, x) -> Int32.max(m, maxSlot(x)), maxSlot(a), xs)
        case BExpr.Between(_, a, l, h) => Int32.max(maxSlot(a), Int32.max(maxSlot(l), maxSlot(h)))
        case BExpr.Case(b, ws, els)   =>
            let m0 = Int32.max(Option.map(maxSlot, b) |> Option.getWithDefault(-1), Option.map(maxSlot, els) |> Option.getWithDefault(-1));
            List.foldLeft((m, w) -> Int32.max(m, Int32.max(maxSlot(fst(w)), maxSlot(snd(w)))), m0, ws)
        case BExpr.Cast(a, _)         => maxSlot(a)
        case BExpr.Call(_, args)      => List.foldLeft((m, x) -> Int32.max(m, maxSlot(x)), -1, args)
    }

    pub def isConstant(e: BExpr): Bool = maxSlot(e) < 0

    ///
    /// `rowidSlot = e` or `e = rowidSlot` where `e` reads only slots below `limit`.
    ///
    def rowidEquality(c: BExpr, rowidSlot: Int32, limit: Int32): Option[BExpr] = match c {
        case BExpr.Binary(BinOp.Eq, BExpr.Col(slot, _), rhs) if slot == rowidSlot and maxSlot(rhs) < limit => Some(rhs)
        case BExpr.Binary(BinOp.Eq, lhs, BExpr.Col(slot, _)) if slot == rowidSlot and maxSlot(lhs) < limit => Some(lhs)
        case _ => None
    }

    ///
    /// Expands `*` and binds each result column; returns the expressions and their names.
    ///
    def bindResultColumns(cols: List[ResultColumn], scope: Scope, aggs: Option[MutList[(String, AggSpec), r]]): (List[BExpr], List[String]) \ {r, Fail} =
        let bound = List.flatMap(c -> match c {
            case ResultColumn.AllOf(q) =>
                let tables = match q {
                    case None => scope#tables
                    case Some(name) => List.filter(sc -> matchesTable(name, sc), scope#tables)
                };
                if (List.isEmpty(tables)) Fail.fail(SqlError.Runtime(match q { case Some(n) => "no such table: ${n}" case None => "no tables specified" }))
                else List.flatMap(sc -> Vector.toList(Vector.mapWithIndex((i, col) -> (BExpr.Col(sc#offset + i, snd(col)), fst(col)), sc#columns))
                    |> List.filter(p -> not List.memberOf(String.toLowerCase(snd(p)), sc#hidden)), tables)
            case ResultColumn.Col(e, Some(a), _) => (bindExpr(e, scope, aggs), a) :: Nil
            case ResultColumn.Col(e, None, text) =>
                let name = match e {
                    case Expr.Column(q, n) => match lookupColumn(q, n, scope) {
                        case Ok((_, _, declared)) => declared
                        case Err(_)               => text
                    }
                    case _ => text
                };
                (bindExpr(e, scope, aggs), name) :: Nil
        }, cols);
        (List.map(fst, bound), List.map(snd, bound))

    ///
    /// Resolves a result-column number or alias; `None` if `e` is neither.
    ///
    def resolveAlias(e: Expr, aliases: List[(String, BExpr)], projection: List[BExpr]): Option[BExpr] \ Fail = match e {
        case Expr.Lit(Value.Integer(k)) =>
            let n = List.length(projection);
            if (k < 1i64 or k > Int32.toInt64(n)) Fail.fail(SqlError.Runtime("term out of range - should be between 1 and ${n}"))
            else List.nth(Int64.clampToInt32(min = 0, max = Int32.maxValue(), k) - 1, projection)
        case Expr.Column(None, name) =>
            let lower = String.toLowerCase(name);
            List.find(p -> fst(p) == lower, aliases) |> Option.map(snd)
        case _ => None
    }

    ///
    /// GROUP BY terms: column numbers, aliases of non-aggregate result columns, or expressions.
    ///
    def bindKey(e: Expr, scope: Scope, aliases: List[(String, BExpr)], projection: List[BExpr]): BExpr \ Fail = match resolveAlias(e, aliases, projection) {
        case Some(b) => b
        case None    => bindExpr(e, scope, None)
    }

    ///
    /// ORDER BY terms: aliases and column numbers take precedence over columns.
    ///
    def bindOrderKey(e: Expr, scope: Scope, aggs: Option[MutList[(String, AggSpec), r]], aliases: List[(String, BExpr)], projection: List[BExpr]): BExpr \ {r, Fail} =
        match resolveAlias(e, aliases, projection) {
            case Some(b) => b
            case None    => bindWithAliases(e, scope, aggs, aliases, true)
        }

    ///
    /// Binds `e`; unqualified names that are not columns may be result aliases
    /// (HAVING). With `aliasFirst`, aliases win over columns (ORDER BY).
    ///
    def bindWithAliases(e: Expr, scope: Scope, aggs: Option[MutList[(String, AggSpec), r]], aliases: List[(String, BExpr)], aliasFirst: Bool): BExpr \ {r, Fail} = match e {
        case Expr.Column(None, name) =>
            let found = List.find(p -> fst(p) == String.toLowerCase(name), aliases) |> Option.map(snd);
            match (found, lookupColumn(None, name, scope)) {
                case (Some(a), Ok(_))  => if (aliasFirst) a else bindExpr(e, scope, aggs)
                case (Some(a), Err(_)) => a
                case (None, _)         => bindExpr(e, scope, aggs)
            }
        case Expr.Unary(op, a)        => BExpr.Unary(op, bindWithAliases(a, scope, aggs, aliases, aliasFirst))
        case Expr.Binary(op, a, b)    => BExpr.Binary(op, bindWithAliases(a, scope, aggs, aliases, aliasFirst), bindWithAliases(b, scope, aggs, aliases, aliasFirst))
        case Expr.Like(n, a, p, esc)  => BExpr.Like(n, bindWithAliases(a, scope, aggs, aliases, aliasFirst), bindWithAliases(p, scope, aggs, aliases, aliasFirst), Option.map(x -> bindWithAliases(x, scope, aggs, aliases, aliasFirst), esc))
        case Expr.In(n, a, xs)        => BExpr.In(n, bindWithAliases(a, scope, aggs, aliases, aliasFirst), List.map(x -> bindWithAliases(x, scope, aggs, aliases, aliasFirst), xs))
        case Expr.Between(n, a, lo, hi) => BExpr.Between(n, bindWithAliases(a, scope, aggs, aliases, aliasFirst), bindWithAliases(lo, scope, aggs, aliases, aliasFirst), bindWithAliases(hi, scope, aggs, aliases, aliasFirst))
        case Expr.Case(base, whens, els) =>
            BExpr.Case(Option.map(x -> bindWithAliases(x, scope, aggs, aliases, aliasFirst), base),
                List.map(w -> (bindWithAliases(fst(w), scope, aggs, aliases, aliasFirst), bindWithAliases(snd(w), scope, aggs, aliases, aliasFirst)), whens),
                Option.map(x -> bindWithAliases(x, scope, aggs, aliases, aliasFirst), els))
        case Expr.Cast(a, t)          => BExpr.Cast(bindWithAliases(a, scope, aggs, aliases, aliasFirst), Schema.affinityOf(Some(t)))
        case _                        => bindExpr(e, scope, aggs)
    }

    ///
    /// Binds an expression. Aggregate calls are allowed only when `aggs` is
    /// given; each becomes a slot after the input row.
    ///
    pub def bindExpr(e: Expr, scope: Scope, aggs: Option[MutList[(String, AggSpec), r]]): BExpr \ {r, Fail} = match e {
        case Expr.Lit(v)              => BExpr.Lit(v)
        case Expr.Column(q, name)     => match lookupColumn(q, name, scope) {
            case Ok((slot, aff, _)) => BExpr.Col(slot, aff)
            case Err(msg)           => Fail.fail(SqlError.Runtime(msg))
        }
        case Expr.Star(_)             => Fail.fail(SqlError.Runtime("* is only allowed as a result column or in count(*)"))
        case Expr.Unary(op, a)        => BExpr.Unary(op, bindExpr(a, scope, aggs))
        case Expr.Binary(op, a, b)    => BExpr.Binary(op, bindExpr(a, scope, aggs), bindExpr(b, scope, aggs))
        case Expr.Like(n, a, p, esc)  => BExpr.Like(n, bindExpr(a, scope, aggs), bindExpr(p, scope, aggs), Option.map(x -> bindExpr(x, scope, aggs), esc))
        case Expr.In(n, a, xs)        => BExpr.In(n, bindExpr(a, scope, aggs), List.map(x -> bindExpr(x, scope, aggs), xs))
        case Expr.Between(n, a, lo, hi) => BExpr.Between(n, bindExpr(a, scope, aggs), bindExpr(lo, scope, aggs), bindExpr(hi, scope, aggs))
        case Expr.Case(base, whens, els) =>
            BExpr.Case(Option.map(x -> bindExpr(x, scope, aggs), base),
                List.map(w -> (bindExpr(fst(w), scope, aggs), bindExpr(snd(w), scope, aggs)), whens),
                Option.map(x -> bindExpr(x, scope, aggs), els))
        case Expr.Cast(a, t)          => BExpr.Cast(bindExpr(a, scope, aggs), Schema.affinityOf(Some(t)))
        case Expr.Call(f, distinct, args) =>
            let lower = String.toLowerCase(f);
            if (Ast.isAggregateCall(f, args)) match aggs {
                case None => Fail.fail(SqlError.Runtime("misuse of aggregate function ${f}()"))
                case Some(list) =>
                    let key = Ast.exprToSql(e);
                    let existing = MutList.toList(list) |> List.zipWithIndex |> List.find(p -> fst(snd(p)) == key) |> Option.map(fst);
                    let index = match existing {
                        case Some(i) => i
                        case None =>
                            // arguments may not contain aggregates themselves
                            let spec = match (lower, args) {
                                case ("count", Expr.Star(_) :: Nil) => { name = lower, arg = None, distinct = distinct, separator = None }
                                case ("group_concat", a :: sep :: Nil) =>
                                    { name = lower, arg = Some(bindExpr(a, scope, None)), distinct = distinct, separator = Some(bindExpr(sep, scope, None)) }
                                case (_, a :: Nil) => { name = lower, arg = Some(bindExpr(a, scope, None)), distinct = distinct, separator = None }
                                case _ => Fail.fail(SqlError.Runtime("wrong number of arguments to function ${f}()"))
                            };
                            MutList.push((key, spec), list);
                            MutList.length(list) - 1
                    };
                    BExpr.Col(scope#width + index, Affinity.BlobAffinity)
            }
            else if (distinct) Fail.fail(SqlError.Runtime("DISTINCT is not allowed in ${f}()"))
            else BExpr.Call(lower, List.map(x -> bindExpr(x, scope, aggs), args))
    }

    def isRowidName(name: String): Bool =
        let lower = String.toLowerCase(name);
        lower == "rowid" or lower == "_rowid_" or lower == "oid"

    def matchesTable(name: String, sc: TableScope): Bool =
        let lower = String.toLowerCase(name);
        (not String.isEmpty(sc#tableName) and String.toLowerCase(sc#tableName) == lower) or Option.exists(a -> String.toLowerCase(a) == lower, sc#asName)

    ///
    /// Finds `q.name` among the tables in scope: slot, affinity and declared name.
    ///
    def lookupColumn(q: Option[String], name: String, scope: Scope): Result[String, (Int32, Affinity, String)] =
        let candidates = match q {
            case None => scope#tables
            case Some(t) => List.filter(sc -> matchesTable(t, sc), scope#tables)
        };
        let full = match q { case Some(t) => "${t}.${name}" case None => name };
        let hits = List.filterMap(sc -> match columnSlot(name, sc) {
            case Some((slot, aff)) =>
                // unqualified names skip columns folded away by USING / NATURAL
                if (Option.isEmpty(q) and List.memberOf(String.toLowerCase(name), sc#hidden)) None
                else Some((slot, aff, fst(Vector.get(slot - sc#offset, sc#columns))))
            case None => match sc#rowidSlot {
                case Some(rowidSlot) if isRowidName(name) =>
                    let declared = if (rowidSlot - sc#offset < Vector.length(sc#columns)) fst(Vector.get(rowidSlot - sc#offset, sc#columns)) else name;
                    Some((rowidSlot, Affinity.IntegerAffinity, declared))
                case _ => None
            }
        }, candidates);
        match hits {
            case Nil      => if (Option.isEmpty(q) or not List.isEmpty(candidates)) Err("no such column: ${full}") else Err("no such column: ${full}")
            case h :: Nil => Ok(h)
            case _        => Err("ambiguous column name: ${full}")
        }

}
