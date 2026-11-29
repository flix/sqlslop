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

    use SqlSlop.Eval
    use SqlSlop.Eval.Collation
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
    use SqlSlop.Sql.Ast.CompoundOp
    use SqlSlop.Sql.Ast.CompoundTerm
    use SqlSlop.Sql.Ast.Cte
    use SqlSlop.Sql.Ast.Expr
    use SqlSlop.Sql.Ast.FrameBound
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
        // RIGHT (and, with the flag, FULL) outer join: left input and its width,
        // right relation, FULL flag, ON predicate. Drives from the right side.
        case RightLoop(Plan, Int32, Relation, Bool, Option[BExpr])
        // set operation between two plans with the same width
        case Compound(Plan, CompoundOp, Plan)
        // input, input width, group keys, aggregates; output = representative row ++ aggregate values
        case Aggregate(Plan, Int32, List[BExpr], List[AggSpec])
        // keys with ascending flag and NULLS FIRST flag
        case Sort(Plan, List[(BExpr, Bool, Bool)])
        // window functions: input, input width, one spec per call; output = row ++ one value per spec
        case Window(Plan, Int32, List[WinSpec])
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
        // the current row of a recursive CTE, read from the environment at this base, with this width
        case Current(Int32, Int32)
        // a recursive CTE: initial plan, step plan, distinct (UNION rather than UNION ALL),
        // width, environment base for the step's current row, optional row limit
        case Recursive(Plan, Plan, Bool, Int32, Int32, Option[Int64])
    }

    ///
    /// Rows a recursive CTE may produce before the engine gives up, unless
    /// the recursive SELECT carries its own LIMIT.
    ///
    pub def recursionGuard(): Int64 = 1000000i64

    ///
    /// How the rows of a table are reached.
    ///
    pub enum Access {
        // every row, in rowid order
        case Full
        // the single row with this rowid
        case Rowid(BExpr)
        // index, equality values for a prefix of its columns, then optional
        // lower and upper bounds (value, inclusive) on the next column, and
        // whether the index covers every column the query reads from the table
        case IndexRange(Index, List[BExpr], Option[(BExpr, Bool)], Option[(BExpr, Bool)], Bool)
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
        // a column of an enclosing query: slot in the environment row, affinity
        case Env(Int32, Affinity)
        // `x [NOT] IN (values)` of a materialised uncorrelated subquery, with the subquery column's affinity
        case InSet(Bool, BExpr, Affinity, List[Value])
        // `x [NOT] IN (SELECT …)`: negated, subject, plan, column affinity, highest slot of this query it reads (-1 if none)
        case InSub(Bool, BExpr, Plan, Affinity, Int32)
        // `[NOT] EXISTS (SELECT …)`: negated, plan, highest slot of this query it reads
        case ExistsSub(Bool, Plan, Int32)
        // `(SELECT …)`: plan, highest slot of this query it reads
        case ScalarSub(Plan, Int32)
        // expression under a collating sequence; the flag marks an explicit COLLATE clause
        case Collate(BExpr, Collation, Bool)
        // negated, subject, pattern
        case Glob(Bool, BExpr, BExpr)
        // placeholder for the k-th window function while binding; replaced by a slot afterwards
        case WinRef(Int32)
    }

    pub enum Frame with Eq, ToString {
        case UnboundedPreceding
        case Preceding(Int64)
        case CurrentRow
        case Following(Int64)
        case UnboundedFollowing
    }

    ///
    /// A bound window function call: lower-case name, arguments, partition
    /// keys, order keys (ascending, NULLS FIRST), ROWS (true) or RANGE
    /// frame and its bounds.
    ///
    pub type alias WinSpec = {
        name = String, args = List[BExpr], partitionBy = List[BExpr], orderBy = List[(BExpr, Bool, Bool)],
        rows = Bool, frameStart = Frame, frameEnd = Frame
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
        // the collating sequence of each column (BINARY unless declared on a base table column)
        collations = Vector[Collation],
        offset = Int32, width = Int32, rowidSlot = Option[Int32], indexes = List[Index],
        relation = Relation, hidden = List[String]
    }

    ///
    /// An enclosing query's FROM items and where its row starts in the environment.
    ///
    type alias Level = { tables = List[TableScope], base = Int32 }

    ///
    /// The binding context of one query: its FROM items and row width, the
    /// enclosing queries (outermost first), and the width of the environment
    /// row those enclosing queries form at run time.
    ///
    type alias Scope = { tables = List[TableScope], width = Int32, outers = List[Level], envWidth = Int32, ctes = List[CteBinding] }

    ///
    /// A common table expression in scope: its name, columns and relation.
    ///
    type alias CteBinding = { name = String, columns = Vector[(String, Affinity)], relation = Relation }

    ///
    /// Binds and plans `s` against the schema entries.
    ///
    pub def plan(s: Select, entries: List[Entry]): Query \ Fail = planIn(s, entries, Nil, 0, Nil)

    ///
    /// Plans a query nested in the enclosing levels `outers`, whose rows form
    /// an environment of `envWidth` slots at run time, with the common table
    /// expressions `ctes` in scope. The query's own WITH clause is bound
    /// first, each CTE seeing the ones before it.
    ///
    def planIn(s: Select, entries: List[Entry], outers: List[Level], envWidth: Int32, ctes: List[CteBinding]): Query \ Fail =
        let withCtes = List.foldLeft((acc, c) -> bindCte(c, entries, outers, envWidth, acc) :: acc, ctes, s#ctes);
        let bare = { distinct = s#distinct, columns = s#columns, source = s#source, filter = s#filter, groupBy = s#groupBy, having = s#having,
                     orderBy = s#orderBy, limit = s#limit, offset = s#offset, compounds = s#compounds, ctes = Nil, withRecursive = false, windows = s#windows };
        if (List.isEmpty(s#compounds)) planCore(bare, entries, outers, envWidth, withCtes) else planCompound(bare, entries, outers, envWidth, withCtes)

    ///
    /// Binds one CTE. A body whose last compound term refers to the CTE is
    /// recursive: the preceding terms form the initial query and the last
    /// term the step, which sees the CTE as the current queue row.
    ///
    def bindCte(c: Cte, entries: List[Entry], outers: List[Level], envWidth: Int32, ctes: List[CteBinding]): CteBinding \ Fail = match c {
        case Cte.Cte(name, renames, body) =>
            let lastRefers = match List.last(body#compounds) {
                case Some(CompoundTerm.Term(_, step)) => Ast.referencesTable(step, name)
                case None => false
            };
            let initialBody = { distinct = body#distinct, columns = body#columns, source = body#source, filter = body#filter,
                                groupBy = body#groupBy, having = body#having, orderBy = Nil, limit = None, offset = None,
                                compounds = if (lastRefers) List.take(List.length(body#compounds) - 1, body#compounds) else body#compounds,
                                ctes = body#ctes, withRecursive = body#withRecursive, windows = body#windows };
            if (Ast.referencesTable(initialBody, name)) Fail.fail(SqlError.Runtime("circular reference: ${name}"))
            else if (not lastRefers) {
                let q = planIn(body, entries, outers, envWidth, ctes);
                let columns = cteColumns(name, q, renames);
                { name = name, columns = columns, relation = Relation.Derived(q#plan, Vector.length(columns)) }
            } else {
                if (not List.isEmpty(body#orderBy)) Fail.unsupported("ORDER BY in a recursive common table expression")
                else {
                    let (op, stepSel) = match List.last(body#compounds) { case Some(CompoundTerm.Term(o, q)) => (o, q) case None => bug!("unreachable") };
                    let distinct = match op {
                        case CompoundOp.Union    => true
                        case CompoundOp.UnionAll => false
                        case other => Fail.fail(SqlError.Runtime("recursive common table expression must use UNION or UNION ALL, not ${compoundName(other)}"))
                    };
                    let init = planIn(initialBody, entries, outers, envWidth, ctes);
                    let columns = cteColumns(name, init, renames);
                    let width = Vector.length(columns);
                    let current = { name = name, columns = columns, relation = Relation.Current(envWidth, width) };
                    let step = planIn(stepSel, entries, outers, envWidth, current :: ctes);
                    if (Vector.length(step#columns) != width)
                        Fail.fail(SqlError.Runtime("SELECTs to the left and right of ${compoundName(op)} do not have the same number of result columns"))
                    else {
                        let limit = match body#limit {
                            case None => None
                            case Some(Expr.Lit(Value.Integer(n))) => Some(n)
                            case Some(_) => Fail.unsupported("a non-constant LIMIT on a recursive common table expression")
                        };
                        { name = name, columns = columns, relation = Relation.Recursive(init#plan, step#plan, distinct, width, envWidth, limit) }
                    }
                }
            }
    }

    def cteColumns(name: String, q: Query, renames: List[String]): Vector[(String, Affinity)] \ Fail =
        let n = Vector.length(q#columns);
        if (List.isEmpty(renames)) Vector.zip(q#columns, q#affinities)
        else if (List.length(renames) == n) Vector.zip(List.toVector(renames), q#affinities)
        else Fail.fail(SqlError.Runtime("table ${name} has ${n} values for ${List.length(renames)} columns"))

    ///
    /// Plans a compound SELECT: each core separately, combined left to
    /// right, then ORDER BY (over the result columns only) and LIMIT.
    ///
    def planCompound(s: Select, entries: List[Entry], outers: List[Level], envWidth: Int32, ctes: List[CteBinding]): Query \ Fail =
        let bare = { distinct = s#distinct, columns = s#columns, source = s#source, filter = s#filter, groupBy = s#groupBy,
                     having = s#having, orderBy = Nil, limit = None, offset = None, compounds = Nil, ctes = Nil, withRecursive = false, windows = s#windows };
        let first = planCore(bare, entries, outers, envWidth, ctes);
        let n = Vector.length(first#columns);
        let combined = List.foldLeft((acc, term) -> match term {
            case CompoundTerm.Term(op, q) =>
                let right = planIn(q, entries, outers, envWidth, ctes);
                if (Vector.length(right#columns) != n)
                    Fail.fail(SqlError.Runtime("SELECTs to the left and right of ${compoundName(op)} do not have the same number of result columns"))
                else Plan.Compound(acc, op, right#plan)
        }, first#plan, s#compounds);
        // ORDER BY may name result columns (by alias, name or number) but nothing else
        let resultScope = {
            tables = ({ tableName = "", asName = None, columns = Vector.zip(first#columns, first#affinities), collations = Vector.init(_ -> Collation.Binary, n),
                        offset = 0, width = n, rowidSlot = None, indexes = Nil, relation = Relation.Derived(combined, n), hidden = Nil }) :: Nil,
            width = n, outers = outers, envWidth = envWidth, ctes = ctes };
        let projection = Vector.toList(Vector.mapWithIndex((i, aff) -> BExpr.Col(i, aff), first#affinities));
        let aliases = Vector.toList(Vector.mapWithIndex((i, name) -> (String.toLowerCase(name), BExpr.Col(i, Vector.get(i, first#affinities))), first#columns));
        let orderBy = List.map(o -> {
            let (oe, asc, nulls) = o;
            let key = match resolveAlias(oe, aliases, projection) {
                case Some(b) => b
                case None => match oe {
                    case Expr.Column(None, _) => bindPlain(oe, resultScope, entries)
                    case Expr.Collate(Expr.Column(None, _), _) => bindPlain(oe, resultScope, entries)
                    case _ => Fail.fail(SqlError.Runtime("ORDER BY term does not match any column in the result set"))
                }
            };
            (key, asc, Option.getWithDefault(asc, nulls))
        }, s#orderBy);
        let noScope = { tables = Nil, width = 0, outers = outers, envWidth = envWidth, ctes = ctes };
        let limit = Option.map(e -> bindPlain(e, noScope, entries), s#limit);
        let offset = Option.map(e -> bindPlain(e, noScope, entries), s#offset);
        let sorted = if (List.isEmpty(orderBy)) combined else Plan.Sort(combined, orderBy);
        let limited = if (Option.isEmpty(limit) and Option.isEmpty(offset)) sorted else Plan.Limit(sorted, limit, offset);
        { plan = limited, columns = first#columns, affinities = first#affinities }

    def compoundName(op: CompoundOp): String = match op {
        case CompoundOp.Union     => "UNION"
        case CompoundOp.UnionAll  => "UNION ALL"
        case CompoundOp.Intersect => "INTERSECT"
        case CompoundOp.Except    => "EXCEPT"
    }

    ///
    /// Plans one SELECT core (no set operations).
    ///
    def planCore(s: Select, entries: List[Entry], outers: List[Level], envWidth: Int32, ctes: List[CteBinding]): Query \ Fail = region rc {
        // FROM: tables and their slot ranges
        let scopeOf = (tables, width) -> { tables = tables, width = width, outers = outers, envWidth = envWidth, ctes = ctes };
        let (scope, firstTable, joinScopes) = match s#source {
            case None => (scopeOf(Nil, 0), None, Nil)
            case Some((t, joins)) =>
                let first = tableScope(t, 0, entries, ctes);
                let (joined, _) = List.foldLeft((acc, j) -> {
                    let (scopes, soFar) = acc;
                    let sc0 = tableScope(j#table, soFar#width, entries, ctes);
                    // columns shared through USING / NATURAL are hidden on the right side
                    let shared =
                        if (j#natural) Vector.toList(Vector.map(fst, sc0#columns)) |> List.filter(n -> not Option.isEmpty(findLeftmost(n, soFar)))
                        else j#usingCols;
                    let sc = { tableName = sc0#tableName, asName = sc0#asName, columns = sc0#columns, collations = sc0#collations, offset = sc0#offset, width = sc0#width,
                               rowidSlot = sc0#rowidSlot, indexes = sc0#indexes, relation = sc0#relation, hidden = List.map(String.toLowerCase, shared) };
                    let next = scopeOf(List.append(soFar#tables, sc :: Nil), soFar#width + sc#width);
                    (List.append(scopes, (j, sc, shared) :: Nil), next)
                }, (Nil, scopeOf(first :: Nil, first#width)), joins);
                let all = first :: List.map(x -> { let (_, sc, _) = x; sc }, joined);
                (scopeOf(all, List.foldLeft((w, sc) -> w + sc#width, 0, all)), Some(first), joined)
        };
        // WHERE, split into conjuncts and placed as early as possible
        let filter = Option.map(e -> bindPlain(e, scope, entries), s#filter);
        let conjs = Option.map(conjuncts, filter) |> Option.getWithDefault(Nil);
        // Where each conjunct is evaluated: the first point at which all its
        // slots exist, but never below a RIGHT/FULL join (which null-extends
        // its left side), nor into the ON of a LEFT join's right side.
        let indexed = List.zipWithIndex(joinScopes) |> List.map(p -> (fst(p) + 1, snd(p)));
        let lastOuter = List.foldLeft((acc, p) -> { let (k, (j, _, _)) = p; if (j#kind == JoinKind.Right or j#kind == JoinKind.Full) k else acc }, 0, indexed);
        let natural = c -> {
            let m = maxSlot(c);
            List.foldLeft((acc, p) -> { let (k, (_, sc, _)) = p; if (m >= sc#offset and m < sc#offset + sc#width) k else acc }, 0, indexed)
        };
        let position = c -> Int32.max(natural(c), lastOuter);
        let source = match firstTable {
            case None => Plan.Single
            case Some(first) =>
                let mine = List.filter(c -> position(c) == 0, conjs);
                withFilter(Plan.Scan(first#relation, chooseAccess(first, mine)), mine)
        };
        let joined = List.foldLeft((acc, kjs) -> {
            let (plan0, scopeSoFar) = acc;
            let (k, js) = kjs;
            let (j, sc, shared) = js;
            let scopeHere = scopeOf(List.append(scopeSoFar#tables, sc :: Nil), scopeSoFar#width + sc#width);
            // USING / NATURAL: equalities between the leftmost column of that name and the right one
            let usingConjs = List.map(name -> match (findLeftmost(name, scopeSoFar), columnSlot(name, sc)) {
                case (Some((ls, la)), Some((rs, ra))) => BExpr.Binary(BinOp.Eq, BExpr.Col(ls, la), BExpr.Col(rs, ra))
                case _ => Fail.fail(SqlError.Runtime("cannot join using column ${name} - column not present in both tables"))
            }, shared);
            let on = Option.map(e -> bindPlain(e, scopeHere, entries), j#on);
            let here = List.filter(c -> position(c) == k, conjs);
            let onConjs = List.append(Option.map(conjuncts, on) |> Option.getWithDefault(Nil), usingConjs);
            let plan1 = match j#kind {
                case JoinKind.Left =>
                    withFilter(Plan.NestedLoop(plan0, sc#relation, JoinKind.Left, conjoin(onConjs), chooseAccess(sc, onConjs)), here)
                case JoinKind.Right =>
                    withFilter(Plan.RightLoop(plan0, scopeSoFar#width, sc#relation, false, conjoin(onConjs)), here)
                case JoinKind.Full =>
                    withFilter(Plan.RightLoop(plan0, scopeSoFar#width, sc#relation, true, conjoin(onConjs)), here)
                case kind =>
                    // conjuncts whose natural place is this join go into ON; ones held back by an outer join stay a filter
                    let intoOn = List.filter(c -> natural(c) == k, here);
                    let after = List.filter(c -> natural(c) != k, here);
                    let all = List.append(onConjs, intoOn);
                    withFilter(Plan.NestedLoop(plan0, sc#relation, kind, conjoin(all), chooseAccess(sc, all)), after)
            };
            (plan1, scopeHere)
        }, (source, scopeOf(Option.toList(firstTable), Option.map(f -> f#width, firstTable) |> Option.getWithDefault(0))), indexed);
        let (filtered, _) = joined;
        // conjuncts that reference no table at all (e.g. WHERE 0) when there is no FROM
        let filtered1 = match firstTable {
            case None => withFilter(filtered, conjs)
            case Some(_) => filtered
        };
        // aggregation?
        let aggMode = not List.isEmpty(s#groupBy) or not Option.isEmpty(s#having)
            or List.exists(c -> match c { case ResultColumn.Col(e, _, _) => Ast.containsAggregate(e) case _ => false }, s#columns)
            or List.exists(o -> { let (oe, _, _) = o; Ast.containsAggregate(oe) }, s#orderBy);
        let aggs = if (aggMode) Some(MutList.empty(rc)) else None;
        let winMode = List.exists(c -> match c { case ResultColumn.Col(e, _, _) => Ast.containsWindow(e) case _ => false }, s#columns)
            or List.exists(o -> { let (oe, _, _) = o; Ast.containsWindow(oe) }, s#orderBy);
        let wins = if (winMode) Some(MutList.empty(rc)) else None;
        if (Option.exists(Ast.containsWindow, s#filter) or List.exists(Ast.containsWindow, s#groupBy) or Option.exists(Ast.containsWindow, s#having))
            Fail.fail(SqlError.Runtime("misuse of window function"))
        else ();
        let (projection, names) = bindResultColumns(s#columns, scope, aggs, wins, s#windows, entries);
        let aliases = List.zip(s#columns, projection) |> List.filterMap(p -> match fst(p) {
            case ResultColumn.Col(_, Some(a), _) => Some((String.toLowerCase(a), snd(p)))
            case _ => None
        });
        let aggregated =
            if (aggMode) {
                let keys = List.map(e -> bindKey(e, scope, aliases, projection, entries), s#groupBy);
                let having = Option.map(e -> bindWithAliases(e, scope, aggs, aliases, false, entries), s#having);
                let specs = match aggs { case Some(l) => List.map(snd, MutList.toList(l)) case None => Nil };
                let aggPlan = Plan.Aggregate(filtered1, scope#width, keys, specs);
                match having { case Some(h) => Plan.Filter(aggPlan, h) case None => aggPlan }
            } else filtered1;
        let orderBy = List.map(o -> {
            let (oe, asc, nulls) = o;
            (bindOrderKey(oe, scope, aggs, wins, s#windows, aliases, projection, entries), asc, Option.getWithDefault(asc, nulls))
        }, s#orderBy);
        // aggregates first seen in ORDER BY must be included in the aggregate step: rebuild specs
        let aggregated1 = match (aggregated, aggs) {
            case (Plan.Aggregate(child, w, keys, _), Some(l)) => Plan.Aggregate(child, w, keys, List.map(snd, MutList.toList(l)))
            case (Plan.Filter(Plan.Aggregate(child, w, keys, _), h), Some(l)) => Plan.Filter(Plan.Aggregate(child, w, keys, List.map(snd, MutList.toList(l))), h)
            case (p, _) => p
        };
        let limit = Option.map(e -> bindPlain(e, scopeOf(Nil, 0), entries), s#limit);
        let offset = Option.map(e -> bindPlain(e, scopeOf(Nil, 0), entries), s#offset);
        // window functions run over the (aggregated) rows; their placeholders become slots after the aggregates
        let aggCount = match aggs { case Some(l) => MutList.length(l) case None => 0 };
        let winBase = scope#width + aggCount;
        let specs = match wins { case Some(l) => List.map(snd, MutList.toList(l)) case None => Nil };
        let windowed = if (List.isEmpty(specs)) aggregated1 else Plan.Window(aggregated1, winBase, specs);
        let resolveWin = e -> resolveWinRefs(e, winBase);
        let projection1 = List.map(resolveWin, projection);
        let orderBy1 = List.map(k -> { let (e, asc, nf) = k; (resolveWin(e), asc, nf) }, orderBy);
        // covering indexes: an index access needs no table row when the query reads only indexed columns
        let used = region rc2 {
            let acc = MutSet.empty(rc2);
            let addAll = e -> slotsOfExpr(e, scope#envWidth, scope#width, true, acc);
            planSlots(windowed, scope#envWidth, scope#width, acc);
            List.forEach(addAll, projection1);
            List.forEach(k -> { let (e, _, _) = k; addAll(e) }, orderBy1);
            Option.forEach(addAll, limit);
            Option.forEach(addAll, offset);
            MutSet.toSet(acc)
        };
        let allScopes = scope#tables;
        let windowed1 = markCovering(windowed, allScopes, used);
        // ORDER BY satisfied by the access path's own order needs no sort
        let keysSorted = List.isEmpty(joinScopes) and not aggMode and not winMode and orderedBy(windowed1, Option.toList(firstTable), orderBy1);
        let sorted = if (List.isEmpty(orderBy1) or keysSorted) windowed1 else Plan.Sort(windowed1, orderBy1);
        let projected = Plan.Project(sorted, projection1);
        let distinct = if (s#distinct) Plan.Distinct(projected) else projected;
        let limited = if (Option.isEmpty(limit) and Option.isEmpty(offset)) distinct else Plan.Limit(distinct, limit, offset);
        { plan = limited, columns = List.toVector(names), affinities = List.toVector(List.map(exprAffinity, projection)) }
    }


    ///
    /// The affinity an expression carries into comparisons and derived tables.
    ///
    pub def exprAffinity(e: BExpr): Affinity = match e {
        case BExpr.Col(_, aff)      => aff
        case BExpr.Env(_, aff)      => aff
        case BExpr.Cast(_, aff)     => aff
        case BExpr.Collate(a, _, _) => exprAffinity(a)
        case _                      => Affinity.BlobAffinity
    }

    ///
    /// Builds the scope of one FROM item: a base table, a view (planned like
    /// a derived table), or a parenthesised SELECT.
    ///
    def tableScope(t: Ast.TableRef, offset: Int32, entries: List[Entry], ctes: List[CteBinding]): TableScope \ Fail = match t#source {
        case TableSource.Derived(q) => derivedScope("", t#asName, planIn(q, entries, Nil, 0, ctes), Nil, offset)
        case TableSource.Named(name) => match List.find(c -> String.toLowerCase(c#name) == String.toLowerCase(name), ctes) {
            case Some(c) =>
                { tableName = c#name, asName = t#asName, columns = c#columns, collations = Vector.init(_ -> Collation.Binary, Vector.length(c#columns)),
                  offset = offset, width = Vector.length(c#columns), rowidSlot = None, indexes = Nil, relation = c#relation, hidden = Nil }
            case None => match Schema.findTable(name, entries) {
            case None => Fail.fail(SqlError.Runtime("no such table: ${name}"))
            case Some(e) =>
                if (e#kind == "view") {
                    let cv = Schema.viewInfo(e);
                    derivedScope(cv#name, t#asName, plan(cv#body, entries), cv#columns, offset)
                } else {
                    let table = Schema.tableInfo(e);
                    let n = Vector.length(table#columns);
                    let collations = Vector.map(c -> match c#collation {
                        case None => Collation.Binary
                        case Some(nm) => match Eval.collationFromName(nm) {
                            case Some(co) => co
                            case None => Fail.fail(SqlError.Runtime("no such collation sequence: ${nm}"))
                        }
                    }, table#columns);
                    { tableName = table#name, asName = t#asName, columns = Vector.map(c -> (c#name, c#affinity), table#columns), collations = collations,
                      offset = offset, width = n + 1, rowidSlot = if (table#withoutRowid) None else Some(offset + Option.getWithDefault(n, table#rowidAlias)),
                      indexes = Schema.usableIndexes(table#name, entries), relation = Relation.Base(table), hidden = Nil }
                }
            }
        }
    }

    def derivedScope(name: String, asName: Option[String], q: Query, renames: List[String], offset: Int32): TableScope \ Fail =
        let n = Vector.length(q#columns);
        let names =
            if (List.isEmpty(renames)) q#columns
            else if (List.length(renames) == n) List.toVector(renames)
            else Fail.fail(SqlError.Runtime("expected ${n} columns for ${name} but got ${List.length(renames)}"));
        { tableName = name, asName = asName, columns = Vector.zip(names, q#affinities), collations = Vector.init(_ -> Collation.Binary, n),
          offset = offset, width = n, rowidSlot = None, indexes = Nil, relation = Relation.Derived(q#plan, n), hidden = Nil }

    ///
    /// The slot and affinity of column `name` in one scope (hidden columns included).
    ///
    def columnSlot(name: String, sc: TableScope): Option[(Int32, Affinity)] = Option.map(t -> { let (sl, af, _) = t; (sl, af) }, columnSlotC(name, sc))

    ///
    /// The slot, affinity and collation of column `name` in one scope.
    ///
    def columnSlotC(name: String, sc: TableScope): Option[(Int32, Affinity, Collation)] =
        let lower = String.toLowerCase(name);
        Vector.findIndexOf(c -> String.toLowerCase(fst(c)) == lower, sc#columns)
            |> Option.map(i -> (sc#offset + i, snd(Vector.get(i, sc#columns)), if (i < Vector.length(sc#collations)) Vector.get(i, sc#collations) else Collation.Binary))

    ///
    /// The leftmost visible (not hidden) column called `name` across the scope.
    ///
    def findLeftmost(name: String, scope: Scope): Option[(Int32, Affinity)] =
        let lower = String.toLowerCase(name);
        List.findMap(sc -> if (List.memberOf(lower, sc#hidden)) None else columnSlot(name, sc), scope#tables)

    ///
    /// Collects the slots of this query that an expression reads: `Col`
    /// slots when `top`, and references from nested subqueries to this
    /// query's level (environment slots in `[lo, lo + width)`).
    ///
    def slotsOfExpr(e: BExpr, lo: Int32, width: Int32, top: Bool, acc: MutSet[Int32, r]): Unit \ { Read[r], Write[r] } =
        let go = x -> slotsOfExpr(x, lo, width, top, acc);
        let sub = p -> planSlotsNested(p, lo, width, acc);
        match e {
            case BExpr.Col(slot, _) => if (top) MutSet.add(slot, acc) else ()
            case BExpr.Env(slot, _) => if (slot >= lo and slot < lo + width) MutSet.add(slot - lo, acc) else ()
            case BExpr.InSub(_, a, p, _, _) => { go(a); sub(p) }
            case BExpr.ExistsSub(_, p, _) => sub(p)
            case BExpr.ScalarSub(p, _) => sub(p)
            case _ => { let _ = mapExprChildren(e, x -> { go(x); x }); () }
        }

    ///
    /// Slots of this query read by a nested plan (only through Env references).
    ///
    def planSlotsNested(p: Plan, lo: Int32, width: Int32, acc: MutSet[Int32, r]): Unit \ { Read[r], Write[r] } =
        let _ = mapExprs(p, e -> { slotsOfExpr(e, lo, width, false, acc); e });
        ()

    ///
    /// Slots read by the expressions of this query's own plan nodes.
    ///
    def planSlots(p: Plan, lo: Int32, width: Int32, acc: MutSet[Int32, r]): Unit \ { Read[r], Write[r] } =
        let ex = e -> slotsOfExpr(e, lo, width, true, acc);
        let access = a -> match a {
            case Access.Rowid(e) => ex(e)
            case Access.IndexRange(_, eqs, l, h, _) => { List.forEach(ex, eqs); Option.forEach(b -> ex(fst(b)), l); Option.forEach(b -> ex(fst(b)), h) }
            case Access.Full => ()
        };
        let rel = r -> match r {
            case Relation.Derived(sub, _) => planSlotsNested(sub, lo, width, acc)
            case Relation.Recursive(i, st, _, _, _, _) => { planSlotsNested(i, lo, width, acc); planSlotsNested(st, lo, width, acc) }
            case _ => ()
        };
        match p {
            case Plan.Single => ()
            case Plan.Scan(r, a) => { rel(r); access(a) }
            case Plan.Filter(c, e) => { planSlots(c, lo, width, acc); ex(e) }
            case Plan.NestedLoop(c, r, _, on, a) => { planSlots(c, lo, width, acc); rel(r); Option.forEach(ex, on); access(a) }
            case Plan.RightLoop(c, _, r, _, on) => { planSlots(c, lo, width, acc); rel(r); Option.forEach(ex, on) }
            case Plan.Compound(a, _, b) => { planSlots(a, lo, width, acc); planSlots(b, lo, width, acc) }
            case Plan.Aggregate(c, _, keys, specs) => {
                planSlots(c, lo, width, acc);
                List.forEach(ex, keys);
                List.forEach(sp -> { Option.forEach(ex, sp#arg); Option.forEach(ex, sp#separator) }, specs)
            }
            case Plan.Sort(c, keys) => { planSlots(c, lo, width, acc); List.forEach(k -> { let (e, _, _) = k; ex(e) }, keys) }
            case Plan.Window(c, _, specs) => {
                planSlots(c, lo, width, acc);
                List.forEach(sp -> { List.forEach(ex, sp#args); List.forEach(ex, sp#partitionBy); List.forEach(k -> { let (e, _, _) = k; ex(e) }, sp#orderBy) }, specs)
            }
            case Plan.Project(c, es) => { planSlots(c, lo, width, acc); List.forEach(ex, es) }
            case Plan.Distinct(c) => planSlots(c, lo, width, acc)
            case Plan.Limit(c, l, o) => { planSlots(c, lo, width, acc); Option.forEach(ex, l); Option.forEach(ex, o) }
        }

    ///
    /// Marks index accesses as covering when every slot of their table in
    /// `used` is an indexed column (or the key the entry carries). The FROM
    /// plan is left-deep: the innermost Scan is the first scope and each
    /// NestedLoop/RightLoop the next.
    ///
    def markCovering(p: Plan, scopes: List[TableScope], used: Set[Int32]): Plan =
        let covers = (sc, ix) -> {
            let indexed = Vector.toList(Vector.map(c -> Option.map(fst, columnSlot(fst(c), sc)), ix#columns)) |> List.filterMap(x -> x);
            let keySlots = match sc#relation {
                case Relation.Base(t) =>
                    if (t#withoutRowid) List.filterMap(c -> Option.map(fst, columnSlot(c, sc)), t#primaryKey)
                    else Option.toList(sc#rowidSlot) `List.append` Option.toList(Option.map(i -> sc#offset + i, t#rowidAlias))
                case _ => Nil
            };
            let available = List.append(indexed, keySlots);
            Set.forAll(slot -> slot < sc#offset or slot >= sc#offset + sc#width or List.memberOf(slot, available), used)
        };
        let mark = (sc, a) -> match a {
            case Access.IndexRange(ix, eqs, lo, hi, _) => Access.IndexRange(ix, eqs, lo, hi, ix#isTable or covers(sc, ix))
            case other => other
        };
        match (p, List.reverse(scopes)) {
            case (Plan.Scan(r, a), sc :: _) => Plan.Scan(r, mark(sc, a))
            case (Plan.Filter(c, e), _) => Plan.Filter(markCovering(c, scopes, used), e)
            case (Plan.NestedLoop(c, r, k, on, a), sc :: rest) => Plan.NestedLoop(markCovering(c, List.reverse(rest), used), r, k, on, mark(sc, a))
            case (Plan.RightLoop(c, w, r, full, on), _ :: rest) => Plan.RightLoop(markCovering(c, List.reverse(rest), used), w, r, full, on)
            case (Plan.Aggregate(c, w, keys, specs), _) => Plan.Aggregate(markCovering(c, scopes, used), w, keys, specs)
            case (Plan.Window(c, w, specs), _) => Plan.Window(markCovering(c, scopes, used), w, specs)
            case _ => p
        }

    ///
    /// Whether rows of a single-table plan already come out in the order of
    /// `keys`: a rowid-table scan or rowid lookup orders by rowid, an index
    /// access by the index columns after its equality prefix, a WITHOUT
    /// ROWID scan by the primary key. Keys must be ascending with NULLS
    /// FIRST, on plain columns with the index's collation.
    ///
    def orderedBy(p: Plan, scopes: List[TableScope], keys: List[(BExpr, Bool, Bool)]): Bool = match (p, scopes) {
        case (Plan.Filter(c, _), _) => orderedBy(c, scopes, keys)
        case (Plan.Scan(Relation.Base(t), a), sc :: Nil) =>
            let order: List[(Int32, Collation)] = match a {
                case Access.Full =>
                    if (t#withoutRowid) List.zip(List.filterMap(c -> Option.map(fst, columnSlot(c, sc)), t#primaryKey), Vector.toList(Vector.map(c -> Option.flatMap(Eval.collationFromName, c) |> Option.getWithDefault(Collation.Binary), Schema.primaryKeyCollations(t))))
                    else Option.toList(Option.map(slot -> (slot, Collation.Binary), sc#rowidSlot))
                case Access.Rowid(_) => Option.toList(Option.map(slot -> (slot, Collation.Binary), sc#rowidSlot))
                case Access.IndexRange(ix, eqs, _, _, _) =>
                    let cols = Vector.toList(Vector.mapWithIndex((i, c) -> (columnSlot(fst(c), sc), Option.flatMap(Eval.collationFromName, if (i < Vector.length(ix#collations)) Vector.get(i, ix#collations) else None) |> Option.getWithDefault(Collation.Binary)), ix#columns));
                    // entries continue with the rowid (or the primary key) after the indexed columns
                    let keyOrder =
                        if (ix#isTable) Nil
                        else if (t#withoutRowid) List.zip(List.filterMap(c -> Option.map(fst, columnSlot(c, sc)), t#primaryKey), Vector.toList(Vector.map(c -> Option.flatMap(Eval.collationFromName, c) |> Option.getWithDefault(Collation.Binary), Schema.primaryKeyCollations(t))))
                        else Option.toList(Option.map(slot -> (slot, Collation.Binary), sc#rowidSlot));
                    List.append(List.drop(List.length(eqs), cols) |> List.filterMap(c -> Option.map(sl -> (fst(sl), snd(c)), fst(c))), keyOrder)
            };
            let keyCols = List.map(k -> { let (e, asc, nf) = k; if (asc and nf) Option.map(slot -> (slot, collationFor(e)), colSlotOf(e)) else None }, keys);
            if (List.exists(Option.isEmpty, keyCols)) false
            else {
                let wanted = List.filterMap(x -> x, keyCols);
                List.length(wanted) <= List.length(order) and List.forAll(pr -> fst(pr) == snd(pr), List.zip(wanted, List.take(List.length(wanted), order)))
            }
        case _ => false
    }

    def collationFor(e: BExpr): Collation = match collationOf(e) {
        case Some((co, _)) => co
        case None          => Collation.Binary
    }

    ///
    /// Picks the access path for a table given the conjuncts that can be
    /// evaluated once its row is available: a rowid equality first, then the
    /// index with the longest equality prefix (plus a range on the next
    /// column), else a full scan. Expressions used as keys may only read
    /// slots of tables to the left.
    ///
    def chooseAccess(sc: TableScope, conjs: List[BExpr]): Access =
        let byRowid = match sc#rowidSlot {
            case Some(rowidSlot) => List.findMap(c -> rowidEquality(c, rowidSlot, sc#offset), conjs)
            case None => None
        };
        match byRowid {
            case Some(key) => Access.Rowid(key)
            case None =>
                let candidates = List.filterMap(ix -> indexAccess(sc, ix, conjs), sc#indexes);
                match List.sortWith((a, b) -> Order.compare(snd(b), snd(a)), candidates) {
                    case (access, _) :: _ => access
                    case Nil => Access.Full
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
            let ixColl = Vector.map(c -> Option.flatMap(Eval.collationFromName, c) |> Option.getWithDefault(Collation.Binary), ix#collations);
            let collAt = i -> if (i < Vector.length(ixColl)) Vector.get(i, ixColl) else Collation.Binary;
            // `slot = e` or `e = slot` where the comparison's collation is the index column's
            def equalityOn(slot, co) = List.findMap(c -> match c {
                case BExpr.Binary(BinOp.Eq, l, e) if colSlotOf(l) == Some(slot) and outer(e) and comparisonCollation(l, e) == co => Some(e)
                case BExpr.Binary(BinOp.Eq, e, r) if colSlotOf(r) == Some(slot) and outer(e) and comparisonCollation(e, r) == co => Some(e)
                case _ => None
            }, conjs);
            def prefix(rest, i, acc) = match rest {
                case Some(slot) :: more => match equalityOn(slot, collAt(i)) {
                    case Some(e) => prefix(more, i + 1, e :: acc)
                    case None    => (List.reverse(acc), Some((slot, collAt(i))))
                }
                case _ => (List.reverse(acc), None)
            };
            let (eqs, next) = prefix(slots, 0, Nil);
            let (lower, upper) = match next {
                case None => (None, None)
                case Some((slot, co)) => rangeOn(slot, co, conjs, outer)
            };
            let hasRange = not Option.isEmpty(lower) or not Option.isEmpty(upper);
            if (List.isEmpty(eqs) and not hasRange) None
            else Some((Access.IndexRange(ix, eqs, lower, upper, false), (List.length(eqs), if (hasRange) 1 else 0)))
        }

    ///
    /// Lower and upper bounds on `slot` from `<`, `<=`, `>`, `>=` and BETWEEN conjuncts.
    ///
    def rangeOn(slot: Int32, co: Collation, conjs: List[BExpr], outer: BExpr -> Bool): (Option[(BExpr, Bool)], Option[(BExpr, Bool)]) =
        let isCol = l -> colSlotOf(l) == Some(slot);
        List.foldLeft((acc, c) -> {
            let (lo, hi) = acc;
            match c {
                case BExpr.Binary(BinOp.Gt, l, e) if isCol(l) and outer(e) and comparisonCollation(l, e) == co => (Some((e, false)), hi)
                case BExpr.Binary(BinOp.Ge, l, e) if isCol(l) and outer(e) and comparisonCollation(l, e) == co => (Some((e, true)), hi)
                case BExpr.Binary(BinOp.Lt, l, e) if isCol(l) and outer(e) and comparisonCollation(l, e) == co => (lo, Some((e, false)))
                case BExpr.Binary(BinOp.Le, l, e) if isCol(l) and outer(e) and comparisonCollation(l, e) == co => (lo, Some((e, true)))
                case BExpr.Binary(BinOp.Lt, e, r) if isCol(r) and outer(e) and comparisonCollation(e, r) == co => (Some((e, false)), hi)
                case BExpr.Binary(BinOp.Le, e, r) if isCol(r) and outer(e) and comparisonCollation(e, r) == co => (Some((e, true)), hi)
                case BExpr.Binary(BinOp.Gt, e, r) if isCol(r) and outer(e) and comparisonCollation(e, r) == co => (lo, Some((e, false)))
                case BExpr.Binary(BinOp.Ge, e, r) if isCol(r) and outer(e) and comparisonCollation(e, r) == co => (lo, Some((e, true)))
                case BExpr.Between(false, l, lb, hb) if isCol(l) and outer(lb) and outer(hb) and comparisonCollation(l, lb) == co => (Some((lb, true)), Some((hb, true)))
                // LIKE 'prefix%' on a NOCASE index, GLOB 'prefix*' on a BINARY one, for TEXT columns
                case BExpr.Like(false, l, BExpr.Lit(Value.Text(pat)), None) if isCol(l) and co == Collation.NoCase and exprAffinity(l) == Affinity.TextAffinity =>
                    match prefixBounds(pat, "%_") { case Some(b) => b case None => acc }
                case BExpr.Glob(false, l, BExpr.Lit(Value.Text(pat))) if isCol(l) and co == Collation.Binary and exprAffinity(l) == Affinity.TextAffinity =>
                    match prefixBounds(pat, "*?[") { case Some(b) => b case None => acc }
                case _ => acc
            }
        }, (None, None), conjs)

    ///
    /// The range `[prefix, prefix-with-last-char-incremented)` for a pattern
    /// whose literal prefix (before the first wildcard) is non-empty ASCII.
    ///
    def prefixBounds(pat: String, wildcards: String): Option[(Option[(BExpr, Bool)], Option[(BExpr, Bool)])] =
        let chars = String.toList(pat);
        let prefix = List.takeWhile(c -> not String.contains(substr = Char.toString(c), wildcards), chars);
        let n = List.length(prefix);
        if (n == 0 or n == List.length(chars) or not List.forAll(c -> Char.toBmpCodePoint(c) < 127, prefix)) None
        else {
            let lastCp = Char.toBmpCodePoint(Option.getWithDefault(' ', List.last(prefix)));
            let lo = List.foldLeft((acc, c) -> acc + Char.toString(c), "", prefix);
            let hi = String.takeLeft(n - 1, lo) + CodePoint.toString(lastCp + 1);
            Some((Some((BExpr.Lit(Value.Text(lo)), true)), Some((BExpr.Lit(Value.Text(hi)), false))))
        }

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
                case Plan.Scan(Relation.Recursive(i, st, _, _, _, _), _) =>
                    List.append(lines(i, depth + 1), List.append(lines(st, depth + 1), "${pad}SCAN RECURSIVE CTE" :: Nil))
                case Plan.Scan(rel, a) => "${pad}${describeAccess(rel, a)}" :: Nil
                case Plan.Filter(c, _) => List.append(lines(c, depth + 1), "${pad}FILTER" :: Nil)
                case Plan.NestedLoop(c, Relation.Derived(sub, _), kind, _, _) =>
                    List.append(lines(c, depth + 1), List.append(lines(sub, depth + 1), "${pad}${kindName(kind)} JOIN SCAN SUBQUERY" :: Nil))
                case Plan.NestedLoop(c, rel, kind, _, a) =>
                    List.append(lines(c, depth + 1), "${pad}${kindName(kind)} JOIN ${describeAccess(rel, a)}" :: Nil)
                case Plan.RightLoop(c, _, Relation.Derived(sub, _), full, _) =>
                    List.append(lines(c, depth + 1), List.append(lines(sub, depth + 1), "${pad}${if (full) "FULL" else "RIGHT"} JOIN SCAN SUBQUERY" :: Nil))
                case Plan.RightLoop(c, _, rel, full, _) =>
                    List.append(lines(c, depth + 1), "${pad}${if (full) "FULL" else "RIGHT"} JOIN ${describeAccess(rel, Access.Full)}" :: Nil)
                case Plan.Compound(a, op, b) =>
                    List.append(lines(a, depth + 1), List.append(lines(b, depth + 1), "${pad}${compoundName(op)}" :: Nil))
                case Plan.Aggregate(c, _, keys, specs) =>
                    List.append(lines(c, depth + 1), "${pad}AGGREGATE ${List.length(specs)} functions GROUP BY ${List.length(keys)} keys" :: Nil)
                case Plan.Sort(c, keys) => List.append(lines(c, depth + 1), "${pad}SORT BY ${List.length(keys)} keys" :: Nil)
                case Plan.Window(c, _, specs) => List.append(lines(c, depth + 1), "${pad}WINDOW ${List.length(specs)} functions" :: Nil)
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
        case JoinKind.Right => "RIGHT"
        case JoinKind.Full  => "FULL"
    }

    def describeAccess(rel: Relation, a: Access): String = match (rel, a) {
        case (Relation.Derived(_, _), _) => "SCAN SUBQUERY"
        case (Relation.Current(_, _), _) => "SCAN CTE ROW"
        case (Relation.Recursive(_, _, _, _, _, _), _) => "SCAN RECURSIVE CTE"
        case (Relation.Base(t), Access.Full) => "SCAN ${t#name}"
        case (Relation.Base(t), Access.Rowid(_)) => "SEARCH ${t#name} USING INTEGER PRIMARY KEY (rowid=?)"
        case (Relation.Base(t), Access.IndexRange(ix, eqs, lo, hi, covering)) =>
            let names = Vector.toList(Vector.map(fst, ix#columns));
            let eqTerms = List.map(n -> "${n}=?", List.take(List.length(eqs), names));
            let next = Option.getWithDefault("?", List.nth(List.length(eqs), names));
            let loTerm = match lo { case Some((_, inc)) => ("${next}>${if (inc) "=" else ""}?") :: Nil case None => Nil };
            let hiTerm = match hi { case Some((_, inc)) => ("${next}<${if (inc) "=" else ""}?") :: Nil case None => Nil };
            let how = if (ix#isTable) "PRIMARY KEY" else if (covering) "COVERING INDEX ${ix#name}" else "INDEX ${ix#name}";
            "SEARCH ${t#name} USING ${how} (${String.intercalate(" AND ", List.append(eqTerms, List.append(loTerm, hiTerm)))})"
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
        case BExpr.Env(_, _)          => -1
        case BExpr.InSet(_, a, _, _)  => maxSlot(a)
        case BExpr.InSub(_, a, _, _, r) => Int32.max(maxSlot(a), r)
        case BExpr.ExistsSub(_, _, r) => r
        case BExpr.ScalarSub(_, r)    => r
        case BExpr.Collate(a, _, _)   => maxSlot(a)
        case BExpr.Glob(_, a, p)      => Int32.max(maxSlot(a), maxSlot(p))
        case BExpr.WinRef(_)          => -1
    }

    ///
    /// The outcome of preparing one subquery: the rows of an uncorrelated
    /// one, evaluated once, or the prepared plan of a correlated one.
    ///
    pub enum Prepared {
        case Rows(List[Vector[Value]])
        case Sub(Plan)
    }

    ///
    /// Rebuilds an expression with `f` applied to its immediate children
    /// (subquery plans are not children).
    ///
    pub def mapExprChildren(e: BExpr, f: BExpr -> BExpr \ ef): BExpr \ ef = match e {
        case BExpr.Lit(_)                  => e
        case BExpr.Col(_, _)               => e
        case BExpr.Env(_, _)               => e
        case BExpr.Unary(op, a)            => BExpr.Unary(op, f(a))
        case BExpr.Binary(op, a, b)        => BExpr.Binary(op, f(a), f(b))
        case BExpr.Like(n, a, b, esc)      => BExpr.Like(n, f(a), f(b), Option.map(f, esc))
        case BExpr.In(n, a, xs)            => BExpr.In(n, f(a), List.map(f, xs))
        case BExpr.Between(n, a, l, h)     => BExpr.Between(n, f(a), f(l), f(h))
        case BExpr.Case(b, ws, els)        => BExpr.Case(Option.map(f, b), List.map(w -> (f(fst(w)), f(snd(w))), ws), Option.map(f, els))
        case BExpr.Cast(a, aff)            => BExpr.Cast(f(a), aff)
        case BExpr.Call(name, args)        => BExpr.Call(name, List.map(f, args))
        case BExpr.InSet(n, a, aff, vs)    => BExpr.InSet(n, f(a), aff, vs)
        case BExpr.InSub(n, a, sub, aff, r) => BExpr.InSub(n, f(a), sub, aff, r)
        case BExpr.ExistsSub(_, _, _)      => e
        case BExpr.ScalarSub(_, _)         => e
        case BExpr.Collate(a, co, x)       => BExpr.Collate(f(a), co, x)
        case BExpr.Glob(n, a, pat)         => BExpr.Glob(n, f(a), f(pat))
        case BExpr.WinRef(_)               => e
    }

    ///
    /// Visits every subquery of an expression in a fixed order (children
    /// first), replacing each node by `f`'s outcome for its plan.
    ///
    def walkSubqueries(e: BExpr, f: Plan -> Prepared \ ef): BExpr \ ef =
        let e1 = mapExprChildren(e, x -> walkSubqueries(x, f));
        match e1 {
            case BExpr.InSub(neg, a, sub, aff, r) => match f(sub) {
                case Prepared.Rows(rows) => BExpr.InSet(neg, a, aff, firstColumn(rows))
                case Prepared.Sub(q)     => BExpr.InSub(neg, a, q, aff, r)
            }
            case BExpr.ExistsSub(neg, sub, r) => match f(sub) {
                case Prepared.Rows(rows) => BExpr.Lit(SqlSlop.Eval.ofBool(not List.isEmpty(rows) != neg))
                case Prepared.Sub(q)     => BExpr.ExistsSub(neg, q, r)
            }
            case BExpr.ScalarSub(sub, r) => match f(sub) {
                case Prepared.Rows(rows) => BExpr.Lit(match firstColumn(rows) { case v :: _ => v case Nil => Value.Null })
                case Prepared.Sub(q)     => BExpr.ScalarSub(q, r)
            }
            case other => other
        }

    def firstColumn(rows: List[Vector[Value]]): List[Value] =
        List.map(row -> if (Vector.length(row) > 0) Vector.get(0, row) else Value.Null, rows)

    ///
    /// The subquery plans of a plan, in the order `replaceSubqueries` expects.
    ///
    pub def subqueryPlans(p: Plan): List[Plan] = region rc {
        let acc = MutList.empty(rc);
        let _ = mapExprs(p, e -> walkSubqueries(e, sub -> { MutList.push(sub, acc); Prepared.Sub(sub) }));
        MutList.toList(acc)
    }

    ///
    /// Replaces the subqueries of a plan, in `subqueryPlans` order, by their outcomes.
    ///
    pub def replaceSubqueries(p: Plan, prepared: List[Prepared]): Plan = region rc {
        let rest = Ref.fresh(rc, prepared);
        mapExprs(p, e -> walkSubqueries(e, _ -> match Ref.get(rest) {
            case x :: more => { Ref.put(more, rest); x }
            case Nil       => bug!("subquery count mismatch while preparing a plan")
        }))
    }

    ///
    /// Applies `f` to every expression of a plan, including the plans of
    /// derived relations. Subquery plans inside expressions are `f`'s business.
    ///
    pub def mapExprs(p: Plan, f: BExpr -> BExpr \ ef): Plan \ ef =
        let rel = r -> match r {
            case Relation.Derived(sub, w) => Relation.Derived(mapExprs(sub, f), w)
            case Relation.Recursive(i, st, d, w, b, l) => Relation.Recursive(mapExprs(i, f), mapExprs(st, f), d, w, b, l)
            case other => other
        };
        let acc = a -> match a {
            case Access.Full => Access.Full
            case Access.Rowid(e) => Access.Rowid(f(e))
            case Access.IndexRange(ix, eqs, lo, hi, cov) =>
                Access.IndexRange(ix, List.map(f, eqs), Option.map(b -> (f(fst(b)), snd(b)), lo), Option.map(b -> (f(fst(b)), snd(b)), hi), cov)
        };
        match p {
            case Plan.Single => Plan.Single
            case Plan.Scan(r, a) => Plan.Scan(rel(r), acc(a))
            case Plan.Filter(c, e) => Plan.Filter(mapExprs(c, f), f(e))
            case Plan.NestedLoop(c, r, k, on, a) => Plan.NestedLoop(mapExprs(c, f), rel(r), k, Option.map(f, on), acc(a))
            case Plan.RightLoop(c, w, r, full, on) => Plan.RightLoop(mapExprs(c, f), w, rel(r), full, Option.map(f, on))
            case Plan.Compound(a, op, b) => Plan.Compound(mapExprs(a, f), op, mapExprs(b, f))
            case Plan.Aggregate(c, w, keys, specs) =>
                Plan.Aggregate(mapExprs(c, f), w, List.map(f, keys),
                    List.map(sp -> { name = sp#name, arg = Option.map(f, sp#arg), distinct = sp#distinct, separator = Option.map(f, sp#separator) }, specs))
            case Plan.Sort(c, keys) => Plan.Sort(mapExprs(c, f), List.map(k -> { let (e, asc, nf) = k; (f(e), asc, nf) }, keys))
            case Plan.Window(c, w, specs) => Plan.Window(mapExprs(c, f), w, List.map(sp -> {
                name = sp#name, args = List.map(f, sp#args), partitionBy = List.map(f, sp#partitionBy),
                orderBy = List.map(k -> { let (e, asc, nf) = k; (f(e), asc, nf) }, sp#orderBy),
                rows = sp#rows, frameStart = sp#frameStart, frameEnd = sp#frameEnd }, specs))
            case Plan.Project(c, es) => Plan.Project(mapExprs(c, f), List.map(f, es))
            case Plan.Distinct(c) => Plan.Distinct(mapExprs(c, f))
            case Plan.Limit(c, l, o) => Plan.Limit(mapExprs(c, f), Option.map(f, l), Option.map(f, o))
        }

    ///
    /// The highest environment slot in `[from, to)` read anywhere in the plan
    /// (nested subqueries included), relative to `from`; -1 if none.
    ///
    pub def envRefMax(p: Plan, lo: Int32, hi: Int32): Int32 = region rc {
        let best = Ref.fresh(rc, -1);
        let _ = mapExprs(p, e -> { envRefMaxExpr(e, lo, hi, best); e });
        Ref.get(best)
    }

    def envRefMaxExpr(e: BExpr, lo: Int32, hi: Int32, best: Ref[Int32, r]): Unit \ { Read[r], Write[r] } =
        let go = x -> envRefMaxExpr(x, lo, hi, best);
        match e {
            case BExpr.Env(slot, _) => if (slot >= lo and slot < hi and slot - lo > Ref.get(best)) Ref.put(slot - lo, best) else ()
            case BExpr.Lit(_) => ()
            case BExpr.Col(_, _) => ()
            case BExpr.Unary(_, a) => go(a)
            case BExpr.Binary(_, a, b) => { go(a); go(b) }
            case BExpr.Like(_, a, b, esc) => { go(a); go(b); Option.forEach(go, esc) }
            case BExpr.In(_, a, xs) => { go(a); List.forEach(go, xs) }
            case BExpr.Between(_, a, l, h) => { go(a); go(l); go(h) }
            case BExpr.Case(b, ws, els) => { Option.forEach(go, b); List.forEach(w -> { go(fst(w)); go(snd(w)) }, ws); Option.forEach(go, els) }
            case BExpr.Cast(a, _) => go(a)
            case BExpr.Call(_, args) => List.forEach(go, args)
            case BExpr.InSet(_, a, _, _) => go(a)
            case BExpr.InSub(_, a, sub, _, _) => { go(a); let m = envRefMax(sub, lo, hi); if (m > Ref.get(best)) Ref.put(m, best) else () }
            case BExpr.ExistsSub(_, sub, _) => { let m = envRefMax(sub, lo, hi); if (m > Ref.get(best)) Ref.put(m, best) else () }
            case BExpr.ScalarSub(sub, _) => { let m = envRefMax(sub, lo, hi); if (m > Ref.get(best)) Ref.put(m, best) else () }
            case BExpr.Collate(a, _, _) => go(a)
            case BExpr.Glob(_, a, pat) => { go(a); go(pat) }
            case BExpr.WinRef(_) => ()
        }

    ///
    /// Returns `true` if the plan reads no enclosing query at all.
    ///
    pub def isUncorrelated(p: Plan): Bool = envRefMax(p, 0, Int32.maxValue()) < 0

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
    def bindResultColumns(cols: List[ResultColumn], scope: Scope, aggs: Option[MutList[(String, AggSpec), r]], wins: Option[MutList[(String, WinSpec), r]], named: List[(String, Ast.WindowSpec)], entries: List[Entry]): (List[BExpr], List[String]) \ { Read[r], Write[r], Fail } =
        let bound = List.flatMap(c -> match c {
            case ResultColumn.AllOf(q) =>
                let tables = match q {
                    case None => scope#tables
                    case Some(name) => List.filter(sc -> matchesTable(name, sc), scope#tables)
                };
                if (List.isEmpty(tables)) Fail.fail(SqlError.Runtime(match q { case Some(n) => "no such table: ${n}" case None => "no tables specified" }))
                else List.flatMap(sc -> Vector.toList(Vector.mapWithIndex((i, col) -> (BExpr.Col(sc#offset + i, snd(col)), fst(col)), sc#columns))
                    |> List.filter(p -> not List.memberOf(String.toLowerCase(snd(p)), sc#hidden)), tables)
            case ResultColumn.Col(e, Some(a), _) => (bindTop(e, scope, aggs, wins, named, entries), a) :: Nil
            case ResultColumn.Col(e, None, text) =>
                let name = match e {
                    case Expr.Column(q, n) => match lookupColumn(q, n, scope) {
                        case Ok((_, _, declared, _, _)) => declared
                        case Err(_)                     => text
                    }
                    case _ => text
                };
                (bindTop(e, scope, aggs, wins, named, entries), name) :: Nil
        }, cols);
        (List.map(fst, bound), List.map(snd, bound))

    ///
    /// Binds a result or ORDER BY expression, registering its window calls.
    /// Window calls are replaced by `WinRef` placeholders; everything else is
    /// bound as usual (aggregates inside window arguments included).
    ///
    def bindTop(e: Expr, scope: Scope, aggs: Option[MutList[(String, AggSpec), r]], wins: Option[MutList[(String, WinSpec), r]], named: List[(String, Ast.WindowSpec)], entries: List[Entry]): BExpr \ { Read[r], Write[r], Fail } = match e {
        case Expr.Window(f, args, spec) => match wins {
            case None => Fail.fail(SqlError.Runtime("misuse of window function ${f}()"))
            case Some(list) =>
                let key = Ast.exprToSql(e);
                let existing = MutList.toList(list) |> List.zipWithIndex |> List.find(p -> fst(snd(p)) == key) |> Option.map(fst);
                let index = match existing {
                    case Some(i) => i
                    case None =>
                        let full = resolveWindow(spec, named, 0);
                        let lower = String.toLowerCase(f);
                        if (not Ast.isWindowOnly(lower) and not Ast.isAggregateName(lower)) Fail.fail(SqlError.Runtime("${f}() may not be used as a window function"))
                        else {
                            // count(*) has no argument; other stars are errors
                            let plainArgs = match args { case Expr.Star(_) :: Nil => if (lower == "count") Nil else args case _ => args };
                            let bound = {
                                name = lower,
                                args = List.map(a -> bindExpr(a, scope, aggs, entries), plainArgs),
                                partitionBy = List.map(a -> bindExpr(a, scope, aggs, entries), full#partitionBy),
                                orderBy = List.map(o -> { let (oe, asc, nulls) = o; (bindExpr(oe, scope, aggs, entries), asc, Option.getWithDefault(asc, nulls)) }, full#orderBy),
                                rows = full#rows,
                                frameStart = frameOf(full#frameStart, full#rows),
                                frameEnd = frameOf(full#frameEnd, full#rows)
                            };
                            MutList.push((key, bound), list);
                            MutList.length(list) - 1
                        }
                };
                BExpr.WinRef(index)
        }
        case Expr.Unary(op, a)        => BExpr.Unary(op, bindTop(a, scope, aggs, wins, named, entries))
        case Expr.Binary(op, a, b)    => BExpr.Binary(op, bindTop(a, scope, aggs, wins, named, entries), bindTop(b, scope, aggs, wins, named, entries))
        case Expr.Cast(a, t)          => BExpr.Cast(bindTop(a, scope, aggs, wins, named, entries), Schema.affinityOf(Some(t)))
        case Expr.Collate(a, name)    => match Eval.collationFromName(name) {
            case Some(co) => BExpr.Collate(bindTop(a, scope, aggs, wins, named, entries), co, true)
            case None     => Fail.fail(SqlError.Runtime("no such collation sequence: ${name}"))
        }
        case Expr.Case(base, whens, els) =>
            BExpr.Case(Option.map(x -> bindTop(x, scope, aggs, wins, named, entries), base),
                List.map(w -> (bindTop(fst(w), scope, aggs, wins, named, entries), bindTop(snd(w), scope, aggs, wins, named, entries)), whens),
                Option.map(x -> bindTop(x, scope, aggs, wins, named, entries), els))
        case Expr.Call(f, d, args) if not Ast.isAggregateCall(f, args) and List.exists(Ast.containsWindow, args) =>
            BExpr.Call(String.toLowerCase(f), List.map(a -> bindTop(a, scope, aggs, wins, named, entries), args)) |> (b -> if (d) Fail.fail(SqlError.Runtime("DISTINCT is not allowed in ${f}()")) else b)
        case _ => if (Ast.containsWindow(e)) Fail.fail(SqlError.Runtime("window functions are not supported in this position")) else bindExpr(e, scope, aggs, entries)
    }

    ///
    /// Resolves a window's base name (`OVER w`, `OVER (w …)`) against the
    /// WINDOW clause, inheriting partitioning, ordering and frame.
    ///
    def resolveWindow(spec: Ast.WindowSpec, named: List[(String, Ast.WindowSpec)], depth: Int32): Ast.WindowSpec \ Fail = match spec#baseName {
        case None => spec
        case Some(b) =>
            if (depth > 16) Fail.fail(SqlError.Runtime("window ${b} is defined in terms of itself"))
            else match List.find(w -> String.toLowerCase(fst(w)) == String.toLowerCase(b), named) {
                case None => Fail.fail(SqlError.Runtime("no such window: ${b}"))
                case Some((_, baseSpec0)) =>
                    let baseSpec = resolveWindow(baseSpec0, named, depth + 1);
                    { baseName = None,
                      partitionBy = if (List.isEmpty(spec#partitionBy)) baseSpec#partitionBy else spec#partitionBy,
                      orderBy = if (List.isEmpty(spec#orderBy)) baseSpec#orderBy else spec#orderBy,
                      rows = if (spec#explicitFrame) spec#rows else baseSpec#rows,
                      frameStart = if (spec#explicitFrame) spec#frameStart else baseSpec#frameStart,
                      frameEnd = if (spec#explicitFrame) spec#frameEnd else baseSpec#frameEnd,
                      explicitFrame = spec#explicitFrame or baseSpec#explicitFrame }
            }
    }

    def frameOf(b: FrameBound, rows: Bool): Frame \ Fail = match b {
        case FrameBound.UnboundedPreceding => Frame.UnboundedPreceding
        case FrameBound.CurrentRow         => Frame.CurrentRow
        case FrameBound.UnboundedFollowing => Frame.UnboundedFollowing
        case FrameBound.Preceding(Expr.Lit(Value.Integer(n))) if rows and n >= 0i64 => Frame.Preceding(n)
        case FrameBound.Following(Expr.Lit(Value.Integer(n))) if rows and n >= 0i64 => Frame.Following(n)
        case FrameBound.Preceding(_) => Fail.unsupported(if (rows) "a non-constant frame offset" else "RANGE frames with offsets")
        case FrameBound.Following(_) => Fail.unsupported(if (rows) "a non-constant frame offset" else "RANGE frames with offsets")
    }

    ///
    /// Replaces window placeholders by their slots after the input row.
    ///
    def resolveWinRefs(e: BExpr, base: Int32): BExpr = match e {
        case BExpr.WinRef(k) => BExpr.Col(base + k, Affinity.BlobAffinity)
        case _ => mapExprChildren(e, x -> resolveWinRefs(x, base))
    }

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
    def bindKey(e: Expr, scope: Scope, aliases: List[(String, BExpr)], projection: List[BExpr], entries: List[Entry]): BExpr \ Fail = match resolveAlias(e, aliases, projection) {
        case Some(b) => b
        case None    => bindPlain(e, scope, entries)
    }

    ///
    /// ORDER BY terms: aliases and column numbers take precedence over columns.
    ///
    def bindOrderKey(e: Expr, scope: Scope, aggs: Option[MutList[(String, AggSpec), r]], wins: Option[MutList[(String, WinSpec), r]], named: List[(String, Ast.WindowSpec)], aliases: List[(String, BExpr)], projection: List[BExpr], entries: List[Entry]): BExpr \ { Read[r], Write[r], Fail } =
        match resolveAlias(e, aliases, projection) {
            case Some(b) => b
            case None    => if (Ast.containsWindow(e)) bindTop(e, scope, aggs, wins, named, entries) else bindWithAliases(e, scope, aggs, aliases, true, entries)
        }

    ///
    /// Binds `e`; unqualified names that are not columns may be result aliases
    /// (HAVING). With `aliasFirst`, aliases win over columns (ORDER BY).
    ///
    def bindWithAliases(e: Expr, scope: Scope, aggs: Option[MutList[(String, AggSpec), r]], aliases: List[(String, BExpr)], aliasFirst: Bool, entries: List[Entry]): BExpr \ { Read[r], Write[r], Fail } = match e {
        case Expr.Column(None, name) =>
            let found = List.find(p -> fst(p) == String.toLowerCase(name), aliases) |> Option.map(snd);
            match (found, lookupColumn(None, name, scope)) {
                case (Some(a), Ok(_))  => if (aliasFirst) a else bindExpr(e, scope, aggs, entries)
                case (Some(a), Err(_)) => a
                case (None, _)         => bindExpr(e, scope, aggs, entries)
            }
        case Expr.Unary(op, a)        => BExpr.Unary(op, bindWithAliases(a, scope, aggs, aliases, aliasFirst, entries))
        case Expr.Binary(op, a, b)    => BExpr.Binary(op, bindWithAliases(a, scope, aggs, aliases, aliasFirst, entries), bindWithAliases(b, scope, aggs, aliases, aliasFirst, entries))
        case Expr.Like(n, a, p, esc)  => BExpr.Like(n, bindWithAliases(a, scope, aggs, aliases, aliasFirst, entries), bindWithAliases(p, scope, aggs, aliases, aliasFirst, entries), Option.map(x -> bindWithAliases(x, scope, aggs, aliases, aliasFirst, entries), esc))
        case Expr.In(n, a, xs)        => BExpr.In(n, bindWithAliases(a, scope, aggs, aliases, aliasFirst, entries), List.map(x -> bindWithAliases(x, scope, aggs, aliases, aliasFirst, entries), xs))
        case Expr.Between(n, a, lo, hi) => BExpr.Between(n, bindWithAliases(a, scope, aggs, aliases, aliasFirst, entries), bindWithAliases(lo, scope, aggs, aliases, aliasFirst, entries), bindWithAliases(hi, scope, aggs, aliases, aliasFirst, entries))
        case Expr.Case(base, whens, els) =>
            BExpr.Case(Option.map(x -> bindWithAliases(x, scope, aggs, aliases, aliasFirst, entries), base),
                List.map(w -> (bindWithAliases(fst(w), scope, aggs, aliases, aliasFirst, entries), bindWithAliases(snd(w), scope, aggs, aliases, aliasFirst, entries)), whens),
                Option.map(x -> bindWithAliases(x, scope, aggs, aliases, aliasFirst, entries), els))
        case Expr.Cast(a, t)          => BExpr.Cast(bindWithAliases(a, scope, aggs, aliases, aliasFirst, entries), Schema.affinityOf(Some(t)))
        case Expr.Collate(a, name)    => match Eval.collationFromName(name) {
            case Some(co) => BExpr.Collate(bindWithAliases(a, scope, aggs, aliases, aliasFirst, entries), co, true)
            case None     => Fail.fail(SqlError.Runtime("no such collation sequence: ${name}"))
        }
        case Expr.Glob(n, a, pat)     => BExpr.Glob(n, bindWithAliases(a, scope, aggs, aliases, aliasFirst, entries), bindWithAliases(pat, scope, aggs, aliases, aliasFirst, entries))
        case _                        => bindExpr(e, scope, aggs, entries)
    }

    ///
    /// Binds an expression. Aggregate calls are allowed only when `aggs` is
    /// given; each becomes a slot after the input row.
    ///
    pub def bindExpr(e: Expr, scope: Scope, aggs: Option[MutList[(String, AggSpec), r]], entries: List[Entry]): BExpr \ { Read[r], Write[r], Fail } = match e {
        case Expr.Lit(v)              => BExpr.Lit(v)
        case Expr.Column(q, name)     => match lookupColumn(q, name, scope) {
            case Ok((slot, aff, _, isEnv, co)) =>
                let col = if (isEnv) BExpr.Env(slot, aff) else BExpr.Col(slot, aff);
                if (co == Collation.Binary) col else BExpr.Collate(col, co, false)
            case Err(msg) => Fail.fail(SqlError.Runtime(msg))
        }
        case Expr.Star(_)             => Fail.fail(SqlError.Runtime("* is only allowed as a result column or in count(*)"))
        case Expr.Unary(op, a)        => BExpr.Unary(op, bindExpr(a, scope, aggs, entries))
        case Expr.Binary(op, a, b)    => BExpr.Binary(op, bindExpr(a, scope, aggs, entries), bindExpr(b, scope, aggs, entries))
        case Expr.Cast(a, t)          => BExpr.Cast(bindExpr(a, scope, aggs, entries), Schema.affinityOf(Some(t)))
        case Expr.Collate(a, name)    => match Eval.collationFromName(name) {
            case Some(co) => BExpr.Collate(bindExpr(a, scope, aggs, entries), co, true)
            case None     => Fail.fail(SqlError.Runtime("no such collation sequence: ${name}"))
        }
        case Expr.Glob(neg, a, pat)   => BExpr.Glob(neg, bindExpr(a, scope, aggs, entries), bindExpr(pat, scope, aggs, entries))
        case Expr.Like(_, _, _, _)    => bindPredicate(e, scope, aggs, entries)
        case Expr.In(_, _, _)         => bindPredicate(e, scope, aggs, entries)
        case Expr.Between(_, _, _, _) => bindPredicate(e, scope, aggs, entries)
        case Expr.Case(_, _, _)       => bindPredicate(e, scope, aggs, entries)
        case Expr.Call(_, _, _)       => bindCall(e, scope, aggs, entries)
        case Expr.InSelect(_, _, _)   => bindSubqueryExpr(e, scope, aggs, entries)
        case Expr.Exists(_, _)        => bindSubqueryExpr(e, scope, aggs, entries)
        case Expr.Scalar(_)           => bindSubqueryExpr(e, scope, aggs, entries)
        case Expr.Window(f, _, _)     => Fail.fail(SqlError.Runtime("misuse of window function ${f}()"))
    }

    ///
    /// Binds an expression in which aggregate calls are not allowed.
    ///
    /// The absent list of aggregates still needs a region: a local one, so
    /// that the heap effects of `bindExpr` do not escape.
    ///
    def bindPlain(e: Expr, scope: Scope, entries: List[Entry]): BExpr \ Fail = region rc {
        bindExpr(e, scope, noAggs(rc), entries)
    }

    ///
    /// No list of aggregates, in the given region.
    ///
    def noAggs(_: Region[r]): Option[MutList[(String, AggSpec), r]] = None

    ///
    /// LIKE, IN, BETWEEN and CASE (kept apart from `bindExpr` to keep each
    /// generated method small).
    ///
    def bindPredicate(e: Expr, scope: Scope, aggs: Option[MutList[(String, AggSpec), r]], entries: List[Entry]): BExpr \ { Read[r], Write[r], Fail } =
        let go = x -> bindExpr(x, scope, aggs, entries);
        match e {
            case Expr.Like(n, a, p, esc)  => BExpr.Like(n, go(a), go(p), Option.map(go, esc))
            case Expr.In(n, a, xs)        => BExpr.In(n, go(a), List.map(go, xs))
            case Expr.Between(n, a, lo, hi) => BExpr.Between(n, go(a), go(lo), go(hi))
            case Expr.Case(base, whens, els) =>
                BExpr.Case(Option.map(go, base), List.map(w -> (go(fst(w)), go(snd(w))), whens), Option.map(go, els))
            case _ => go(e)
        }

    ///
    /// Function calls: aggregates become slots after the input row (when
    /// allowed); scalar functions bind their arguments.
    ///
    def bindCall(e: Expr, scope: Scope, aggs: Option[MutList[(String, AggSpec), r]], entries: List[Entry]): BExpr \ { Read[r], Write[r], Fail } = match e {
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
                                    { name = lower, arg = Some(bindPlain(a, scope, entries)), distinct = distinct, separator = Some(bindPlain(sep, scope, entries)) }
                                case (_, a :: Nil) => { name = lower, arg = Some(bindPlain(a, scope, entries)), distinct = distinct, separator = None }
                                case _ => Fail.fail(SqlError.Runtime("wrong number of arguments to function ${f}()"))
                            };
                            MutList.push((key, spec), list);
                            MutList.length(list) - 1
                    };
                    BExpr.Col(scope#width + index, Affinity.BlobAffinity)
            }
            else if (distinct) Fail.fail(SqlError.Runtime("DISTINCT is not allowed in ${f}()"))
            else BExpr.Call(lower, List.map(x -> bindExpr(x, scope, aggs, entries), args))
        case _ => bindExpr(e, scope, aggs, entries)
    }

    ///
    /// IN (SELECT …), EXISTS and scalar subqueries.
    ///
    def bindSubqueryExpr(e: Expr, scope: Scope, aggs: Option[MutList[(String, AggSpec), r]], entries: List[Entry]): BExpr \ { Read[r], Write[r], Fail } = match e {
        case Expr.InSelect(neg, a, q) =>
            let sub = subquery(q, scope, entries);
            if (Vector.length(sub#columns) != 1) Fail.fail(SqlError.Runtime("sub-select returns ${Vector.length(sub#columns)} columns - expected 1"))
            else BExpr.InSub(neg, bindExpr(a, scope, aggs, entries), sub#plan, Vector.get(0, sub#affinities), envRefMax(sub#plan, scope#envWidth, scope#envWidth + scope#width))
        case Expr.Exists(neg, q) =>
            let sub = subquery(q, scope, entries);
            BExpr.ExistsSub(neg, sub#plan, envRefMax(sub#plan, scope#envWidth, scope#envWidth + scope#width))
        case Expr.Scalar(q) =>
            let sub = subquery(q, scope, entries);
            if (Vector.length(sub#columns) != 1) Fail.fail(SqlError.Runtime("sub-select returns ${Vector.length(sub#columns)} columns - expected 1"))
            else BExpr.ScalarSub(sub#plan, envRefMax(sub#plan, scope#envWidth, scope#envWidth + scope#width))
        case _ => bindExpr(e, scope, aggs, entries)
    }

    ///
    /// The collating sequence an expression carries, and whether it was explicit.
    ///
    pub def collationOf(e: BExpr): Option[(Collation, Bool)] = match e {
        case BExpr.Collate(_, co, explicit) => Some((co, explicit))
        case _ => None
    }

    ///
    /// The collation of a comparison between `a` and `b`: an explicit COLLATE
    /// on either side (left first), else a column's collation (left first), else BINARY.
    ///
    pub def comparisonCollation(a: BExpr, b: BExpr): Collation = match (collationOf(a), collationOf(b)) {
        case (Some((co, true)), _) => co
        case (_, Some((co, true))) => co
        case (Some((co, false)), _) => co
        case (_, Some((co, false))) => co
        case _ => Collation.Binary
    }

    ///
    /// The column slot underneath an optional implicit/explicit COLLATE wrapper.
    ///
    def colSlotOf(e: BExpr): Option[Int32] = match e {
        case BExpr.Col(slot, _)               => Some(slot)
        case BExpr.Collate(BExpr.Col(slot, _), _, _) => Some(slot)
        case _ => None
    }

    ///
    /// Plans a subquery nested in `scope`: the current query becomes the
    /// innermost enclosing level, its row appended to the environment.
    ///
    def subquery(q: Select, scope: Scope, entries: List[Entry]): Query \ Fail =
        planIn(q, entries, List.append(scope#outers, ({ tables = scope#tables, base = scope#envWidth }) :: Nil), scope#envWidth + scope#width, scope#ctes)

    def isRowidName(name: String): Bool =
        let lower = String.toLowerCase(name);
        lower == "rowid" or lower == "_rowid_" or lower == "oid"

    ///
    /// A qualifier names a FROM item by its alias when it has one, else by
    /// its table or view name (an unaliased subquery cannot be qualified).
    ///
    def matchesTable(name: String, sc: TableScope): Bool =
        let lower = String.toLowerCase(name);
        match sc#asName {
            case Some(a) => String.toLowerCase(a) == lower
            case None    => not String.isEmpty(sc#tableName) and String.toLowerCase(sc#tableName) == lower
        }

    ///
    /// Finds `q.name` among the tables in scope, then in the enclosing
    /// queries from the innermost out: slot, affinity, declared name, and
    /// whether the slot is in the environment row rather than the current row.
    ///
    def lookupColumn(q: Option[String], name: String, scope: Scope): Result[String, (Int32, Affinity, String, Bool, Collation)] =
        let full = match q { case Some(t) => "${t}.${name}" case None => name };
        match lookupIn(q, name, scope#tables) {
            case Ok(Some((slot, aff, declared, co))) => Ok((slot, aff, declared, false, co))
            case Err(msg) => Err(msg)
            case Ok(None) =>
                let found = List.findMap(level -> match lookupIn(q, name, level#tables) {
                    case Ok(Some((slot, aff, declared, co))) => Some(Ok((level#base + slot, aff, declared, true, co)))
                    case Err(msg) => Some(Err(msg))
                    case Ok(None) => None
                }, List.reverse(scope#outers));
                match found {
                    case Some(r) => r
                    case None    => Err("no such column: ${full}")
                }
        }

    ///
    /// Looks `q.name` up in one level's tables: `Ok(None)` if absent, `Err` if ambiguous.
    ///
    def lookupIn(q: Option[String], name: String, tables: List[TableScope]): Result[String, Option[(Int32, Affinity, String, Collation)]] =
        let candidates = match q {
            case None => tables
            case Some(t) => List.filter(sc -> matchesTable(t, sc), tables)
        };
        let full = match q { case Some(t) => "${t}.${name}" case None => name };
        let hits = List.filterMap(sc -> match columnSlotC(name, sc) {
            case Some((slot, aff, co)) =>
                // unqualified names skip columns folded away by USING / NATURAL
                if (Option.isEmpty(q) and List.memberOf(String.toLowerCase(name), sc#hidden)) None
                else Some((slot, aff, fst(Vector.get(slot - sc#offset, sc#columns)), co))
            case None => match sc#rowidSlot {
                case Some(rowidSlot) if isRowidName(name) =>
                    let declared = if (rowidSlot - sc#offset < Vector.length(sc#columns)) fst(Vector.get(rowidSlot - sc#offset, sc#columns)) else name;
                    Some((rowidSlot, Affinity.IntegerAffinity, declared, Collation.Binary))
                case _ => None
            }
        }, candidates);
        match hits {
            case Nil      => Ok(None)
            case h :: Nil => Ok(Some(h))
            case _        => Err("ambiguous column name: ${full}")
        }

}
