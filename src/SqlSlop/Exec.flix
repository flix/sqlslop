///
/// Executes physical plans. Each operator handles the `Emit[Row]` of its
/// child and re-emits; blocking operators (Sort) buffer in a region.
///
pub mod SqlSlop.Exec {

    use SqlSlop.BTree
    use SqlSlop.Emit
    use SqlSlop.Emit.Emit
    use SqlSlop.Eval
    use SqlSlop.Fail
    use SqlSlop.Fail.Fail
    use SqlSlop.Pager.Pager
    use SqlSlop.Plan
    use SqlSlop.Plan.BExpr
    use SqlSlop.Plan.Plan
    use SqlSlop.Plan.Query
    use SqlSlop.Record
    use SqlSlop.Schema
    use SqlSlop.Schema.Affinity
    use SqlSlop.Schema.Table
    use SqlSlop.SqlError.SqlError
    use SqlSlop.Sql.Ast.BinOp
    use SqlSlop.Sql.Ast.UnOp
    use SqlSlop.Sql.Parser
    use SqlSlop.Value.Value

    pub type alias Row = Vector[Value]

    ///
    /// Parses, plans and runs `sql`; returns the column names and the rows.
    ///
    pub def runSql(sql: String): (Vector[String], List[Row]) \ {Pager, Fail} =
        let stmt = Parser.parseSelect(sql);
        let q = Plan.plan(stmt, Schema.load());
        (q#columns, runQuery(q))

    ///
    /// Runs a planned query and collects its rows.
    ///
    pub def runQuery(q: Query): List[Row] \ {Pager, Fail} = Emit.collect(() -> execute(q#plan))

    ///
    /// Runs a plan, emitting each output row.
    ///
    pub def execute(p: Plan): Unit \ {Emit[Row], Pager, Fail} = match p {
        case Plan.Single => Emit.emit(Vector#{})
        case Plan.Scan(t) => BTree.forEachRow(t#rootPage, r -> Emit.emit(toRow(t, fst(r), snd(r))))
        case Plan.Lookup(t, key) => match Eval.applyNumericAffinity(eval(key, Vector#{})) {
            case Value.Integer(rowid) => match BTree.tableSeek(t#rootPage, rowid) {
                case Some(payload) => Emit.emit(toRow(t, rowid, payload))
                case None          => ()
            }
            case _ => ()
        }
        case Plan.Filter(child, pred) =>
            run {
                execute(child)
            } with handler Emit {
                def emit(row, k) = {
                    if (Eval.truth(eval(pred, row)) == Some(true)) Emit.emit(row) else ();
                    k()
                }
            }
        case Plan.Sort(child, keys) => region rc {
            let buf = MutList.empty(rc);
            run {
                execute(child)
            } with handler Emit {
                def emit(row, k) = { MutList.push(row, buf); k() }
            };
            MutList.sortWith((a, b) -> compareRows(keys, a, b), buf);
            MutList.forEach(row -> Emit.emit(row), buf)
        }
        case Plan.Limit(child, limit, offset) => region rc {
            let max = match limit {
                case None => -1i64
                case Some(e) => match Eval.castInt(eval(e, Vector#{})) {
                    case Some(n) => if (n < 0i64) -1i64 else n
                    case None    => Fail.fail(SqlError.Runtime("LIMIT must be an integer"))
                }
            };
            let skip = match offset {
                case None => 0i64
                case Some(e) => match Eval.castInt(eval(e, Vector#{})) {
                    case Some(n) => Int64.max(0i64, n)
                    case None    => Fail.fail(SqlError.Runtime("OFFSET must be an integer"))
                }
            };
            let seen = Ref.fresh(rc, 0i64);
            let sent = Ref.fresh(rc, 0i64);
            run {
                execute(child)
            } with handler Emit {
                def emit(row, k) = {
                    let i = Ref.get(seen);
                    Ref.put(i + 1i64, seen);
                    if (i >= skip and (max < 0i64 or Ref.get(sent) < max)) {
                        Ref.put(Ref.get(sent) + 1i64, sent);
                        Emit.emit(row)
                    } else ();
                    k()
                }
            }
        }
        case Plan.Project(child, exprs) =>
            run {
                execute(child)
            } with handler Emit {
                def emit(row, k) = {
                    Emit.emit(List.toVector(List.map(e -> eval(e, row), exprs)));
                    k()
                }
            }
    }

    ///
    /// Builds a row from a table record: the columns (with the rowid in the
    /// alias column, missing trailing columns as NULL) followed by the rowid.
    ///
    def toRow(t: Table, rowid: Int64, payload: Vector[Int8]): Row \ Fail =
        let values = Record.decode(payload);
        let n = Vector.length(t#columns);
        Vector.init(i -> {
            if (i == n) Value.Integer(rowid)
            else if (Some(i) == t#rowidAlias) Value.Integer(rowid)
            else if (i < Vector.length(values)) Vector.get(i, values)
            else Value.Null
        }, n + 1)

    def compareRows(keys: List[(BExpr, Bool)], a: Row, b: Row): Comparison = match keys {
        case Nil => Comparison.EqualTo
        case (e, asc) :: rest =>
            let c = Eval.compare(evalPure(e, a), evalPure(e, b));
            let c1 = if (asc) c else Eval.flip(c);
            if (c1 == Comparison.EqualTo) compareRows(rest, a, b) else c1
    }

    ///
    /// Evaluation inside the sort comparator cannot fail; unknown functions
    /// were rejected at bind time, so an error here yields NULL.
    ///
    def evalPure(e: BExpr, row: Row): Value = match Fail.toResult(() -> eval(e, row)) {
        case Ok(v)  => v
        case Err(_) => Value.Null
    }

    ///
    /// Evaluates a bound expression against a row.
    ///
    pub def eval(e: BExpr, row: Row): Value \ Fail = match e {
        case BExpr.Lit(v)      => v
        case BExpr.Col(i, _)   => if (i < Vector.length(row)) Vector.get(i, row) else Value.Null
        case BExpr.Unary(op, a) => match op {
            case UnOp.Neg => Eval.negate(eval(a, row))
            case UnOp.Pos => eval(a, row)
            case UnOp.Not => Eval.ofTruth(Option.map(b -> not b, Eval.truth(eval(a, row))))
        }
        case BExpr.Binary(BinOp.And, a, b) => match Eval.truth(eval(a, row)) {
            case Some(false) => Eval.ofBool(false)
            case l => match Eval.truth(eval(b, row)) {
                case Some(false) => Eval.ofBool(false)
                case Some(true)  => Eval.ofTruth(l)
                case None        => Value.Null
            }
        }
        case BExpr.Binary(BinOp.Or, a, b) => match Eval.truth(eval(a, row)) {
            case Some(true) => Eval.ofBool(true)
            case l => match Eval.truth(eval(b, row)) {
                case Some(true)  => Eval.ofBool(true)
                case Some(false) => Eval.ofTruth(l)
                case None        => Value.Null
            }
        }
        case BExpr.Binary(op, a, b) =>
            let x = eval(a, row);
            let y = eval(b, row);
            match op {
                case BinOp.Concat => Eval.concat(x, y)
                case BinOp.Add    => Eval.add(x, y)
                case BinOp.Sub    => Eval.sub(x, y)
                case BinOp.Mul    => Eval.mul(x, y)
                case BinOp.Div    => Eval.div(x, y)
                case BinOp.Mod    => Eval.rem(x, y)
                case BinOp.Is     => Eval.ofBool(Eval.compare(x, y) == Comparison.EqualTo)
                case BinOp.IsNot  => Eval.ofBool(Eval.compare(x, y) != Comparison.EqualTo)
                case _            => compareOp(op, a, b, x, y)
            }
        case BExpr.Like(neg, a, p, esc) =>
            let subject = eval(a, row);
            let pattern = eval(p, row);
            let escape = match esc {
                case None => None
                case Some(x) => match Eval.toText(eval(x, row)) {
                    case Some(s) if String.length(s) == 1 => Some(String.charAt(0, s))
                    case _ => Fail.fail(SqlError.Runtime("ESCAPE expression must be a single character"))
                }
            };
            match (Eval.toText(subject), Eval.toText(pattern)) {
                case (Some(s), Some(pt)) => Eval.ofBool(Eval.like(pt, s, escape) != neg)
                case _ => Value.Null
            }
        case BExpr.In(neg, a, xs) =>
            let x = eval(a, row);
            if (x == Value.Null) Value.Null
            else {
                def loop(rest, sawNull) = match rest {
                    case Nil => if (sawNull) Value.Null else Eval.ofBool(neg)
                    case c :: more =>
                        let y = eval(c, row);
                        if (y == Value.Null) loop(more, true)
                        else if (Eval.compare(coerce(a, c, x), coerce(c, a, y)) == Comparison.EqualTo) Eval.ofBool(not neg)
                        else loop(more, sawNull)
                };
                loop(xs, false)
            }
        case BExpr.Between(neg, a, lo, hi) =>
            let x = eval(a, row);
            let ge = compareOp(BinOp.Ge, a, lo, x, eval(lo, row));
            let le = compareOp(BinOp.Le, a, hi, x, eval(hi, row));
            let both = match (Eval.truth(ge), Eval.truth(le)) {
                case (Some(false), _) => Some(false)
                case (_, Some(false)) => Some(false)
                case (Some(true), Some(true)) => Some(true)
                case _ => None
            };
            Eval.ofTruth(Option.map(b -> b != neg, both))
        case BExpr.Case(base, whens, els) =>
            let test = match base {
                case Some(b) => {
                    let bv = eval(b, row);
                    (w -> Eval.compare(bv, eval(w, row)) == Comparison.EqualTo)
                }
                case None => (w -> Eval.truth(eval(w, row)) == Some(true))
            };
            def loop(rest) = match rest {
                case Nil => match els { case Some(x) => eval(x, row) case None => Value.Null }
                case (w, t) :: more => if (test(w)) eval(t, row) else loop(more)
            };
            loop(whens)
        case BExpr.Cast(a, aff) => Eval.cast(aff, eval(a, row))
        case BExpr.Call(f, args) => Eval.callFunction(f, List.map(x -> eval(x, row), args))
    }

    ///
    /// A comparison operator with SQLite's affinity rules applied to the operands.
    ///
    def compareOp(op: BinOp, a: BExpr, b: BExpr, x: Value, y: Value): Value =
        if (x == Value.Null or y == Value.Null) Value.Null
        else {
            let c = Eval.compare(coerce(a, b, x), coerce(b, a, y));
            Eval.ofBool(match op {
                case BinOp.Eq => c == Comparison.EqualTo
                case BinOp.Ne => c != Comparison.EqualTo
                case BinOp.Lt => c == Comparison.LessThan
                case BinOp.Le => c != Comparison.GreaterThan
                case BinOp.Gt => c == Comparison.GreaterThan
                case _        => c != Comparison.LessThan
            })
        }

    ///
    /// Converts `value` (of expression `self`) for comparison with `other`:
    /// numeric affinity on one side pulls a text/blob/no-affinity operand
    /// to numeric; TEXT affinity on one side pulls a no-affinity operand to text.
    ///
    def coerce(self: BExpr, other: BExpr, value: Value): Value = match (affinityOf(self), affinityOf(other)) {
        case (None, Some(aff)) => Eval.applyAffinity(aff, value)
        case (Some(Affinity.BlobAffinity), Some(aff)) => if (isNumericAffinity(aff)) Eval.applyAffinity(aff, value) else value
        case (Some(Affinity.TextAffinity), Some(aff)) => if (isNumericAffinity(aff)) Eval.applyAffinity(aff, value) else value
        case _ => value
    }

    def isNumericAffinity(aff: Affinity): Bool = match aff {
        case Affinity.IntegerAffinity => true
        case Affinity.RealAffinity    => true
        case Affinity.NumericAffinity => true
        case _                        => false
    }

    def affinityOf(e: BExpr): Option[Affinity] = match e {
        case BExpr.Col(_, aff)  => Some(aff)
        case BExpr.Cast(_, aff) => Some(aff)
        case _                  => None
    }

}
