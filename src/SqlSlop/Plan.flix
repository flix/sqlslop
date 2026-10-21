///
/// Binding and planning: resolves the names in a parsed `SELECT` against
/// the schema and chooses the physical operators `Exec` will run.
///
pub mod SqlSlop.Plan {

    use SqlSlop.Fail
    use SqlSlop.Fail.Fail
    use SqlSlop.Schema
    use SqlSlop.Schema.Affinity
    use SqlSlop.Schema.Entry
    use SqlSlop.Schema.Table
    use SqlSlop.SqlError.SqlError
    use SqlSlop.Sql.Ast
    use SqlSlop.Sql.Ast.BinOp
    use SqlSlop.Sql.Ast.Expr
    use SqlSlop.Sql.Ast.ResultColumn
    use SqlSlop.Sql.Ast.Select
    use SqlSlop.Sql.Ast.UnOp
    use SqlSlop.Value.Value

    ///
    /// Physical operators. Rows flow bottom-up through `Emit`.
    ///
    pub enum Plan {
        // One row with no columns (SELECT without FROM).
        case Single
        // Every row of the table: its columns (rowid in the alias slot) then the rowid.
        case Scan(Table)
        // The row whose rowid equals the expression, if any.
        case Lookup(Table, BExpr)
        case Filter(Plan, BExpr)
        // keys with ascending flags
        case Sort(Plan, List[(BExpr, Bool)])
        // limit, offset
        case Limit(Plan, Option[BExpr], Option[BExpr])
        case Project(Plan, List[BExpr])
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

    pub type alias Query = { plan = Plan, columns = Vector[String] }

    ///
    /// Columns visible while binding: each has a name and a slot.
    ///
    type alias Scope = { tableName = String, asName = Option[String], table = Table, rowidSlot = Int32 }

    ///
    /// Binds and plans `s` against the schema entries.
    ///
    pub def plan(s: Select, entries: List[Entry]): Query \ Fail =
        if (s#distinct) Fail.unsupported("DISTINCT (milestone 6)")
        else if (not List.isEmpty(s#groupBy) or not Option.isEmpty(s#having)) Fail.unsupported("GROUP BY / HAVING (milestone 6)")
        else {
            let scope = match s#source {
                case None => None
                case Some((t, Nil)) => Some(bindTable(t, entries))
                case Some(_) => Fail.unsupported("JOIN (milestone 6)")
            };
            let (projection, names) = bindResultColumns(s#columns, scope);
            let filter = Option.map(e -> bindExpr(e, scope), s#filter);
            let orderBy = List.map(o -> (bindOrderKey(fst(o), scope, s#columns, projection), snd(o)), s#orderBy);
            let limit = Option.map(e -> bindExpr(e, None), s#limit);
            let offset = Option.map(e -> bindExpr(e, None), s#offset);
            let source = match scope {
                case None => Plan.Single
                case Some(sc) => match Option.flatMap(e -> rowidEquality(e, sc), filter) {
                    case Some(key) => Plan.Lookup(sc#table, key)
                    case None      => Plan.Scan(sc#table)
                }
            };
            let filtered = match filter { case Some(f) => Plan.Filter(source, f) case None => source };
            let sorted = if (List.isEmpty(orderBy)) filtered else Plan.Sort(filtered, orderBy);
            let limited = if (Option.isEmpty(limit) and Option.isEmpty(offset)) sorted else Plan.Limit(sorted, limit, offset);
            { plan = Plan.Project(limited, projection), columns = List.toVector(names) }
        }

    def bindTable(t: Ast.TableRef, entries: List[Entry]): Scope \ Fail = match Schema.findTable(t#name, entries) {
        case None => Fail.fail(SqlError.Runtime("no such table: ${t#name}"))
        case Some(e) =>
            let table = Schema.tableInfo(e);
            let n = Vector.length(table#columns);
            { tableName = table#name, asName = t#asName, table = table,
              rowidSlot = Option.getWithDefault(n, table#rowidAlias) }
    }

    ///
    /// Expands `*` and binds each result column; returns the expressions and their names.
    ///
    def bindResultColumns(cols: List[ResultColumn], scope: Option[Scope]): (List[BExpr], List[String]) \ Fail =
        let bound = List.flatMap(c -> match c {
            case ResultColumn.AllOf(q) => match scope {
                case None => Fail.fail(SqlError.Runtime("no tables specified"))
                case Some(sc) =>
                    if (Option.forAll(name -> matchesTable(name, sc), q))
                        Vector.toList(Vector.mapWithIndex((i, col) -> (BExpr.Col(i, col#affinity), col#name), sc#table#columns))
                    else Fail.fail(SqlError.Runtime("no such table: ${Option.getWithDefault("", q)}"))
            }
            case ResultColumn.Col(e, Some(a)) => (bindExpr(e, scope), a) :: Nil
            case ResultColumn.Col(e, None) =>
                let name = match e {
                    case Expr.Column(_, n) => match scope {
                        case Some(sc) => match Schema.columnIndex(n, sc#table) {
                            case Some(i) => (Vector.get(i, sc#table#columns))#name
                            case None    => match sc#table#rowidAlias {
                                case Some(i) if isRowidName(n) => (Vector.get(i, sc#table#columns))#name
                                case _ => n
                            }
                        }
                        case None => n
                    }
                    case _ => Ast.exprToSql(e)
                };
                (bindExpr(e, scope), name) :: Nil
        }, cols);
        (List.map(fst, bound), List.map(snd, bound))

    ///
    /// ORDER BY keys may be a result-column number, a result alias, or any expression over the row.
    ///
    def bindOrderKey(e: Expr, scope: Option[Scope], cols: List[ResultColumn], projection: List[BExpr]): BExpr \ Fail = match e {
        case Expr.Lit(Value.Integer(k)) =>
            let n = List.length(projection);
            if (k < 1i64 or k > Int32.toInt64(n)) Fail.fail(SqlError.Runtime("ORDER BY term out of range - should be between 1 and ${n}"))
            else Option.getWithDefault(BExpr.Lit(Value.Null), List.nth(Int64.clampToInt32(min = 0, max = Int32.maxValue(), k) - 1, projection))
        case Expr.Column(None, name) =>
            let lower = String.toLowerCase(name);
            let aliased = List.zip(cols, projection) |> List.find(p -> match fst(p) {
                case ResultColumn.Col(_, Some(a)) => String.toLowerCase(a) == lower
                case _ => false
            });
            match aliased {
                case Some((_, b)) => b
                case None         => bindExpr(e, scope)
            }
        case _ => bindExpr(e, scope)
    }

    pub def bindExpr(e: Expr, scope: Option[Scope]): BExpr \ Fail = match e {
        case Expr.Lit(v)              => BExpr.Lit(v)
        case Expr.Column(q, name)     => bindColumn(q, name, scope)
        case Expr.Star(_)             => Fail.fail(SqlError.Runtime("* is only allowed as a result column or in count(*)"))
        case Expr.Unary(op, a)        => BExpr.Unary(op, bindExpr(a, scope))
        case Expr.Binary(op, a, b)    => BExpr.Binary(op, bindExpr(a, scope), bindExpr(b, scope))
        case Expr.Like(n, a, p, esc)  => BExpr.Like(n, bindExpr(a, scope), bindExpr(p, scope), Option.map(x -> bindExpr(x, scope), esc))
        case Expr.In(n, a, xs)        => BExpr.In(n, bindExpr(a, scope), List.map(x -> bindExpr(x, scope), xs))
        case Expr.Between(n, a, lo, hi) => BExpr.Between(n, bindExpr(a, scope), bindExpr(lo, scope), bindExpr(hi, scope))
        case Expr.Case(base, whens, els) =>
            BExpr.Case(Option.map(x -> bindExpr(x, scope), base),
                List.map(w -> (bindExpr(fst(w), scope), bindExpr(snd(w), scope)), whens),
                Option.map(x -> bindExpr(x, scope), els))
        case Expr.Cast(a, t)          => BExpr.Cast(bindExpr(a, scope), Schema.affinityOf(Some(t)))
        case Expr.Call(f, distinct, args) =>
            if (isAggregate(f)) Fail.unsupported("aggregate function ${f}() (milestone 6)")
            else if (distinct) Fail.fail(SqlError.Runtime("DISTINCT is not allowed in ${f}()"))
            else BExpr.Call(f, List.map(x -> bindExpr(x, scope), args))
    }

    def isAggregate(f: String): Bool = List.memberOf(f, "count" :: "sum" :: "total" :: "avg" :: "group_concat" :: Nil)
        or (false)

    def isRowidName(name: String): Bool =
        let lower = String.toLowerCase(name);
        lower == "rowid" or lower == "_rowid_" or lower == "oid"

    def matchesTable(name: String, sc: Scope): Bool =
        let lower = String.toLowerCase(name);
        String.toLowerCase(sc#tableName) == lower or Option.exists(a -> String.toLowerCase(a) == lower, sc#asName)

    def bindColumn(q: Option[String], name: String, scope: Option[Scope]): BExpr \ Fail = match scope {
        case None => Fail.fail(SqlError.Runtime("no such column: ${name}"))
        case Some(sc) =>
            if (not Option.forAll(t -> matchesTable(t, sc), q)) Fail.fail(SqlError.Runtime("no such column: ${Option.getWithDefault("", q)}.${name}"))
            else match Schema.columnIndex(name, sc#table) {
                case Some(i) => BExpr.Col(i, (Vector.get(i, sc#table#columns))#affinity)
                case None =>
                    if (isRowidName(name)) BExpr.Col(sc#rowidSlot, Affinity.IntegerAffinity)
                    else Fail.fail(SqlError.Runtime("no such column: ${name}"))
            }
    }

    ///
    /// Finds a `rowid = constant` conjunct in the WHERE clause.
    ///
    def rowidEquality(e: BExpr, sc: Scope): Option[BExpr] = match e {
        case BExpr.Binary(BinOp.And, a, b) => match rowidEquality(a, sc) {
            case Some(k) => Some(k)
            case None    => rowidEquality(b, sc)
        }
        case BExpr.Binary(BinOp.Eq, BExpr.Col(slot, _), rhs) if slot == sc#rowidSlot and isConstant(rhs) => Some(rhs)
        case BExpr.Binary(BinOp.Eq, lhs, BExpr.Col(slot, _)) if slot == sc#rowidSlot and isConstant(lhs) => Some(lhs)
        case _ => None
    }

    pub def isConstant(e: BExpr): Bool = match e {
        case BExpr.Lit(_)             => true
        case BExpr.Col(_, _)          => false
        case BExpr.Unary(_, a)        => isConstant(a)
        case BExpr.Binary(_, a, b)    => isConstant(a) and isConstant(b)
        case BExpr.Like(_, a, p, esc) => isConstant(a) and isConstant(p) and Option.forAll(isConstant, esc)
        case BExpr.In(_, a, xs)       => isConstant(a) and List.forAll(isConstant, xs)
        case BExpr.Between(_, a, l, h) => isConstant(a) and isConstant(l) and isConstant(h)
        case BExpr.Case(b, ws, els)   => Option.forAll(isConstant, b) and List.forAll(w -> isConstant(fst(w)) and isConstant(snd(w)), ws) and Option.forAll(isConstant, els)
        case BExpr.Cast(a, _)         => isConstant(a)
        case BExpr.Call(_, args)      => List.forAll(isConstant, args)
    }

}
