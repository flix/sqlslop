///
/// Executes physical plans. Each operator handles the `Emit[Row]` of its
/// child and re-emits; blocking operators (Sort, Aggregate, Distinct, the
/// right side of a join) buffer in a region.
///
pub mod SqlSlop.Exec {

    use SqlSlop.BTree
    use SqlSlop.Emit
    use SqlSlop.Emit.Emit
    use SqlSlop.Eval
    use SqlSlop.Eval.Collation
    use SqlSlop.Fail
    use SqlSlop.Fail.Fail
    use SqlSlop.Pager.Pager
    use SqlSlop.Plan
    use SqlSlop.Plan.Access
    use SqlSlop.Plan.AggSpec
    use SqlSlop.Plan.BExpr
    use SqlSlop.Plan.Frame
    use SqlSlop.Plan.Plan
    use SqlSlop.Plan.Query
    use SqlSlop.Plan.Relation
    use SqlSlop.Plan.WinSpec
    use SqlSlop.Record
    use SqlSlop.Schema
    use SqlSlop.Schema.Affinity
    use SqlSlop.Schema.Table
    use SqlSlop.SqlError.SqlError
    use SqlSlop.Sql.Ast.BinOp
    use SqlSlop.Sql.Ast.CompoundOp
    use SqlSlop.Sql.Ast.JoinKind
    use SqlSlop.Sql.Ast.UnOp
    use SqlSlop.Sql.Parser
    use SqlSlop.Value.Value

    pub type alias Row = Vector[Value]

    ///
    /// Running state of one aggregate within one group.
    ///
    enum Acc {
        case Count(Int64)
        // None until the first non-NULL value
        case Sum(Option[Value])
        case Total(Float64)
        case Avg(Float64, Int64)
        case Min(Value)
        case Max(Value)
        case Concat(Option[String])
    }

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
    pub def runQuery(q: Query): List[Row] \ {Pager, Fail} = runPlan(prepare(q#plan), Vector#{})

    ///
    /// Runs a plan in an environment and collects its rows. Kept small and
    /// separate: it holds the one closure that calls `execute`.
    ///
    def runPlan(p: Plan, env: Row): List[Row] \ {Pager, Fail} = Emit.collect(() -> execute(p, env))

    ///
    /// Evaluates every uncorrelated subquery once and replaces it by its
    /// value: `IN (SELECT …)` becomes a value set, `EXISTS` a 0/1 literal and
    /// a scalar subquery its value. Correlated subqueries are prepared
    /// recursively and stay, running per row. Three passes: list the
    /// subqueries (pure), evaluate (effectful, one small loop), substitute
    /// (pure), so no large effectful recursion is generated.
    ///
    pub def prepare(p: Plan): Plan \ {Pager, Fail} =
        let subs = Plan.subqueryPlans(p);
        let prepared = List.map(sub -> {
            let ready = prepare(sub);
            if (Plan.isUncorrelated(sub)) Plan.Prepared.Rows(runPlan(ready, Vector#{})) else Plan.Prepared.Sub(ready)
        }, subs);
        Plan.replaceSubqueries(p, prepared)

    def firstColumn(rows: List[Row]): List[Value] = List.map(row -> if (Vector.length(row) > 0) Vector.get(0, row) else Value.Null, rows)

    def firstValue(rows: List[Row]): Value = match rows {
        case row :: _ => if (Vector.length(row) > 0) Vector.get(0, row) else Value.Null
        case Nil      => Value.Null
    }

    ///
    /// Runs a plan, emitting each output row. Each operator lives in its own
    /// function: the JVM limits method size and every `run … with handler`
    /// expands to a lot of bytecode. The UNION ALL case recurses directly,
    /// which also keeps the inliner from copying this dispatcher (and the
    /// operators behind it) into every closure that calls it.
    ///
    pub def execute(p: Plan, env: Row): Unit \ {Emit[Row], Pager, Fail} = match p {
        case Plan.Single                                   => Emit.emit(Vector#{})
        case Plan.Scan(rel, access)                        => accessRows(rel, access, Vector#{}, env, row -> Emit.emit(row))
        case Plan.Filter(child, pred)                      => execFilter(child, pred, env)
        case Plan.NestedLoop(left, rel, kind, on, Access.Full) => execNestedLoopFull(left, rel, kind, on, env)
        case Plan.NestedLoop(left, rel, kind, on, access)  => execNestedLoopKeyed(left, rel, kind, on, access, env)
        case Plan.RightLoop(left, leftWidth, rel, full, on) => execRightLoop(left, leftWidth, rel, full, on, env)
        case Plan.Compound(a, CompoundOp.UnionAll, b)      => { execute(a, env); execute(b, env) }
        case Plan.Compound(a, op, b)                       => execCompound(a, op, b, env)
        case Plan.Aggregate(child, width, keys, specs)     => execAggregate(child, width, keys, specs, env)
        case Plan.Sort(child, keys)                        => execSort(child, keys, env)
        case Plan.Window(child, width, specs)              => execWindow(child, width, specs, env)
        case Plan.Project(child, exprs)                    => execProject(child, exprs, env)
        case Plan.Distinct(child)                          => execDistinct(child, env)
        case Plan.Limit(child, limit, offset)              => execLimit(child, limit, offset, env)
    }

    def execFilter(child: Plan, pred: BExpr, env: Row): Unit \ {Emit[Row], Pager, Fail} =
        run {
            execute(child, env)
        } with handler Emit {
            def emit(row, k) = {
                if (Eval.truth(eval(pred, row, env)) == Some(true)) Emit.emit(row) else ();
                k()
            }
        }

    ///
    /// A join whose right side has no usable key: the right relation is
    /// materialised once and every left row is matched against it.
    ///
    def execNestedLoopFull(left: Plan, rel: Relation, kind: JoinKind, on: Option[BExpr], env: Row): Unit \ {Emit[Row], Pager, Fail} = region rc {
        let buf = MutList.empty(rc);
        accessRows(rel, Access.Full, Vector#{}, env, row -> MutList.push(row, buf));
        let right = MutList.toVector(buf);
        let nulls = Vector.init(_ -> Value.Null, relationWidth(rel));
        run {
            execute(left, env)
        } with handler Emit {
            def emit(lrow, k) = {
                let any = Vector.foldLeft((acc, rrow) -> {
                    let row = Vector.append(lrow, rrow);
                    if (onHolds(on, row, env)) { Emit.emit(row); true } else acc
                }, false, right);
                if (not any and kind == JoinKind.Left) Emit.emit(Vector.append(lrow, nulls)) else ();
                k()
            }
        }
    }

    ///
    /// A join whose right side is reached through a key computed from each left row.
    ///
    def execNestedLoopKeyed(left: Plan, rel: Relation, kind: JoinKind, on: Option[BExpr], access: Access, env: Row): Unit \ {Emit[Row], Pager, Fail} =
        let nulls = Vector.init(_ -> Value.Null, relationWidth(rel));
        run {
            execute(left, env)
        } with handler Emit {
            def emit(lrow, k) = region rc {
                let any = Ref.fresh(rc, false);
                accessRows(rel, access, lrow, env, rrow -> {
                    let row = Vector.append(lrow, rrow);
                    if (onHolds(on, row, env)) { Ref.put(true, any); Emit.emit(row) } else ()
                });
                if (not Ref.get(any) and kind == JoinKind.Left) Emit.emit(Vector.append(lrow, nulls)) else ();
                k()
            }
        }

    ///
    /// RIGHT / FULL OUTER JOIN: the left input is materialised, the right
    /// relation drives; right rows without a match are null-extended on the
    /// left, and for FULL the left rows that never matched follow, extended
    /// on the right.
    ///
    def execRightLoop(left: Plan, leftWidth: Int32, rel: Relation, full: Bool, on: Option[BExpr], env: Row): Unit \ {Emit[Row], Pager, Fail} = region rc {
        let buf = MutList.empty(rc);
        run {
            execute(left, env)
        } with handler Emit {
            def emit(row, k) = { MutList.push(row, buf); k() }
        };
        let lefts = MutList.toVector(buf);
        let matched = Array.init(rc, _ -> false, Vector.length(lefts));
        let leftNulls = Vector.init(_ -> Value.Null, leftWidth);
        let rightNulls = Vector.init(_ -> Value.Null, relationWidth(rel));
        let indices = Vector.range(0, Vector.length(lefts));
        accessRows(rel, Access.Full, Vector#{}, env, rrow -> {
            let any = Vector.foldLeft((acc, i) -> {
                let row = Vector.append(Vector.get(i, lefts), rrow);
                if (onHolds(on, row, env)) { Array.put(true, i, matched); Emit.emit(row); true } else acc
            }, false, indices);
            if (not any) Emit.emit(Vector.append(leftNulls, rrow)) else ()
        });
        if (full)
            Vector.forEach(i -> if (Array.get(i, matched)) () else Emit.emit(Vector.append(Vector.get(i, lefts), rightNulls)), indices)
        else ()
    }

    ///
    /// Set operations. UNION ALL concatenates; UNION, INTERSECT and EXCEPT
    /// produce distinct rows, compared under the comparison rules.
    ///
    def execCompound(a: Plan, op: CompoundOp, b: Plan, env: Row): Unit \ {Emit[Row], Pager, Fail} = match op {
        case CompoundOp.UnionAll => { execute(a, env); execute(b, env) }
        case CompoundOp.Union => region rc {
            let seen = MutSet.empty(rc);
            run {
                execute(a, env);
                execute(b, env)
            } with handler Emit {
                def emit(row, k) = {
                    let key = Vector.map(Eval.normalizeKey, row);
                    if (MutSet.memberOf(key, seen)) () else { MutSet.add(key, seen); Emit.emit(row) };
                    k()
                }
            }
        }
        case _ => region rc {
            let right = MutSet.empty(rc);
            run {
                execute(b, env)
            } with handler Emit {
                def emit(row, k) = { MutSet.add(Vector.map(Eval.normalizeKey, row), right); k() }
            };
            let seen = MutSet.empty(rc);
            let keep = op == CompoundOp.Intersect;
            run {
                execute(a, env)
            } with handler Emit {
                def emit(row, k) = {
                    let key = Vector.map(Eval.normalizeKey, row);
                    if (MutSet.memberOf(key, right) == keep and not MutSet.memberOf(key, seen)) { MutSet.add(key, seen); Emit.emit(row) } else ();
                    k()
                }
            }
        }
    }

    def execAggregate(child: Plan, width: Int32, keys: List[BExpr], specs: List[AggSpec], env: Row): Unit \ {Emit[Row], Pager, Fail} = region rc {
        let groups = MutMap.empty(rc);
        // bare columns come from the first row of the group, or from the
        // row of the extreme when there is exactly one min()/max()
        let extreme = match List.filter(sp -> (snd(sp))#name == "min" or (snd(sp))#name == "max", List.zipWithIndex(specs)) {
            case (i, _) :: Nil => Some(i)
            case _ => None
        };
        run {
            execute(child, env)
        } with handler Emit {
            def emit(row, k) = {
                let key = List.toVector(List.map(e -> Eval.normalizeKeyWith(collationFor(e), eval(e, row, env)), keys));
                let (rep, accs) = match MutMap.get(key, groups) {
                    case Some(g) => g
                    case None    => (row, List.map(initial, specs) |> List.toVector)
                };
                let stepped = Vector.mapWithIndex((i, pair) -> step(Option.getWithDefault(countStar(), List.nth(i, specs)), pair, row, env), accs);
                let rep1 = match extreme {
                    case Some(i) if snd(Vector.get(i, stepped)) => row
                    case _ => rep
                };
                MutMap.put(key, (rep1, Vector.map(fst, stepped)), groups);
                k()
            }
        };
        let finals = accs -> Vector.map(a -> finish(fst(a)), accs);
        if (MutMap.isEmpty(groups) and List.isEmpty(keys))
            Emit.emit(Vector.append(Vector.init(_ -> Value.Null, width), finals(List.map(initial, specs) |> List.toVector)))
        else
            MutMap.forEach((_, g) -> Emit.emit(Vector.append(fst(g), finals(snd(g)))), groups)
    }

    ///
    /// Sorts by precomputed key values: evaluating keys (which may run
    /// subqueries) happens while buffering, so the comparator stays pure.
    ///
    def execSort(child: Plan, keys: List[(BExpr, Bool, Bool)], env: Row): Unit \ {Emit[Row], Pager, Fail} = region rc {
        let buf = MutList.empty(rc);
        run {
            execute(child, env)
        } with handler Emit {
            def emit(row, k) = {
                MutList.push((List.map(key -> { let (e, _, _) = key; eval(e, row, env) }, keys), row), buf);
                k()
            }
        };
        let flags = List.map(key -> { let (e, asc, nullsFirst) = key; (asc, nullsFirst, collationFor(e)) }, keys);
        MutList.sortWith((a, b) -> compareKeys(flags, fst(a), fst(b)), buf);
        MutList.forEach(pair -> Emit.emit(snd(pair)), buf)
    }

    ///
    /// Window functions: materialises the input, and for each window call
    /// orders the rows by its partition and order keys, splits them into
    /// partitions and computes one value per row. Output rows are the input
    /// rows (in the first window's order) followed by one value per call.
    ///
    def execWindow(child: Plan, width: Int32, specs: List[WinSpec], env: Row): Unit \ {Emit[Row], Pager, Fail} = region rc {
        let buf = MutList.empty(rc);
        run {
            execute(child, env)
        } with handler Emit {
            def emit(row, k) = { MutList.push(row, buf); k() }
        };
        let rows = MutList.toVector(buf);
        let n = Vector.length(rows);
        let _ = width;
        let results = List.map(spec -> windowColumn(spec, rows, env), specs);
        let order = match List.head(results) { case Some((perm, _)) => perm case None => Vector.range(0, n) };
        Vector.forEach(i -> Emit.emit(Vector.append(Vector.get(i, rows), List.toVector(List.map(r -> Vector.get(i, snd(r)), results)))), order)
    }

    ///
    /// Evaluates one window call over all rows: returns the row order it
    /// used (indices sorted by partition then order keys) and a value per
    /// original row index.
    ///
    def windowColumn(spec: WinSpec, rows: Vector[Row], env: Row): (Vector[Int32], Vector[Value]) \ {Pager, Fail} = region rc {
        let n = Vector.length(rows);
        let pkeys = Vector.map(row -> List.map(e -> Eval.normalizeKeyWith(collationFor(e), eval(e, row, env)), spec#partitionBy), rows);
        let okeys = Vector.map(row -> List.map(k -> { let (e, _, _) = k; eval(e, row, env) }, spec#orderBy), rows);
        let pflags = List.map(_ -> (true, true, Collation.Binary), spec#partitionBy);
        let oflags = List.map(k -> { let (e, asc, nf) = k; (asc, nf, collationFor(e)) }, spec#orderBy);
        let sorted = MutList.empty(rc);
        Vector.forEach(i -> MutList.push(i, sorted), Vector.range(0, n));
        MutList.sortWith((i, j) -> {
            let c = compareKeys(pflags, Vector.get(i, pkeys), Vector.get(j, pkeys));
            if (c != Comparison.EqualTo) c else {
                let c2 = compareKeys(oflags, Vector.get(i, okeys), Vector.get(j, okeys));
                if (c2 != Comparison.EqualTo) c2 else Order.compare(i, j)
            }
        }, sorted);
        let perm = MutList.toVector(sorted);
        let out = Array.init(rc, _ -> Value.Null, n);
        // split the permutation into partitions (runs of equal partition keys)
        def partitions(start, acc) = {
            if (start >= n) List.reverse(acc)
            else {
                def extend(k) = if (k < n and compareKeys(pflags, Vector.get(Vector.get(start, perm), pkeys), Vector.get(Vector.get(k, perm), pkeys)) == Comparison.EqualTo) extend(k + 1) else k;
                let end = extend(start + 1);
                partitions(end, Vector.slice(start = start, end = end, perm) :: acc)
            }
        };
        List.forEach(part -> windowPartition(spec, rows, okeys, oflags, part, env, (pos, v) -> Array.put(v, Vector.get(pos, part), out)), partitions(0, Nil));
        (perm, Array.toVector(out))
    }

    ///
    /// Computes the window value for every row of one partition (`part` is
    /// the row indices in window order), handing each (position, value) to `put`.
    ///
    def windowPartition(spec: WinSpec, rows: Vector[Row], okeys: Vector[List[Value]], oflags: List[(Bool, Bool, Collation)], part: Vector[Int32], env: Row, put: (Int32, Value) -> Unit \ ef): Unit \ {ef, Pager, Fail} =
        let m = Vector.length(part);
        let rowAt = pos -> Vector.get(Vector.get(pos, part), rows);
        // peer groups: first and last position with equal order keys, and the group number (1-based)
        let samePeers = pos -> pos > 0 and compareKeys(oflags, Vector.get(Vector.get(pos - 1, part), okeys), Vector.get(Vector.get(pos, part), okeys)) == Comparison.EqualTo;
        let (firstPeer, groupNo) = {
            def go(pos, gs, g, fp, gn) = if (pos >= m) (List.reverse(fp), List.reverse(gn)) else {
                let gs1 = if (samePeers(pos)) gs else pos;
                let g1 = if (samePeers(pos)) g else g + 1;
                go(pos + 1, gs1, g1, gs1 :: fp, g1 :: gn)
            };
            let (fp, gn) = go(0, 0, 0, Nil, Nil);
            (List.toVector(fp), List.toVector(gn))
        };
        let lastPeer = {
            def go(pos, ge, acc) = if (pos < 0) List.toVector(acc) else {
                let ge1 = if (pos < m - 1 and Vector.get(pos + 1, firstPeer) == Vector.get(pos, firstPeer)) ge else pos;
                go(pos - 1, ge1, ge1 :: acc)
            };
            go(m - 1, m - 1, Nil)
        };
        let frameStart = pos -> match spec#frameStart {
            case Frame.UnboundedPreceding => 0
            case Frame.CurrentRow         => if (spec#rows) pos else Vector.get(pos, firstPeer)
            case Frame.Preceding(k)       => Int32.max(0, pos - Int64.clampToInt32(min = 0, max = Int32.maxValue(), k))
            case Frame.Following(k)       => pos + Int64.clampToInt32(min = 0, max = Int32.maxValue(), k)
            case Frame.UnboundedFollowing => m
        };
        let frameEnd = pos -> match spec#frameEnd {
            case Frame.UnboundedFollowing => m - 1
            case Frame.CurrentRow         => if (spec#rows) pos else Vector.get(pos, lastPeer)
            case Frame.Following(k)       => Int32.min(m - 1, pos + Int64.clampToInt32(min = 0, max = Int32.maxValue(), k))
            case Frame.Preceding(k)       => pos - Int64.clampToInt32(min = 0, max = Int32.maxValue(), k)
            case Frame.UnboundedPreceding => -1
        };
        let argAt = (i, pos) -> match List.nth(i, spec#args) { case Some(e) => eval(e, rowAt(pos), env) case None => Value.Null };
        let intArg = (i, pos, default) -> match List.nth(i, spec#args) {
            case Some(e) => Option.getWithDefault(default, Eval.castInt(eval(e, rowAt(pos), env)))
            case None => default
        };
        let positions = Vector.range(0, m);
        match spec#name {
            case "row_number"   => Vector.forEach(pos -> put(pos, Value.Integer(Int32.toInt64(pos + 1))), positions)
            case "rank"         => Vector.forEach(pos -> put(pos, Value.Integer(Int32.toInt64(Vector.get(pos, firstPeer) + 1))), positions)
            case "dense_rank"   => Vector.forEach(pos -> put(pos, Value.Integer(Int32.toInt64(Vector.get(pos, groupNo)))), positions)
            case "percent_rank" => Vector.forEach(pos -> put(pos, Value.Real(if (m <= 1) 0.0f64 else Int32.toFloat64(Vector.get(pos, firstPeer)) / Int32.toFloat64(m - 1))), positions)
            case "cume_dist"    => Vector.forEach(pos -> put(pos, Value.Real(Int32.toFloat64(Vector.get(pos, lastPeer) + 1) / Int32.toFloat64(m))), positions)
            case "ntile"        => Vector.forEach(pos -> {
                let buckets = Int64.clampToInt32(min = 1, max = Int32.maxValue(), intArg(0, pos, 1i64));
                let size = m / buckets;
                let large = Int32.remainder(m, buckets);
                let smallStart = large * (size + 1);
                let bucket = if (pos < smallStart) pos / (size + 1) + 1 else if (size == 0) large + 1 else large + (pos - smallStart) / size + 1;
                put(pos, Value.Integer(Int32.toInt64(bucket)))
            }, positions)
            case "lag"          => Vector.forEach(pos -> {
                let off = Int64.clampToInt32(min = 0, max = Int32.maxValue(), intArg(1, pos, 1i64));
                put(pos, if (pos - off >= 0) argAt(0, pos - off) else argAt(2, pos))
            }, positions)
            case "lead"         => Vector.forEach(pos -> {
                let off = Int64.clampToInt32(min = 0, max = Int32.maxValue(), intArg(1, pos, 1i64));
                put(pos, if (pos + off < m) argAt(0, pos + off) else argAt(2, pos))
            }, positions)
            case "first_value"  => Vector.forEach(pos -> { let s0 = frameStart(pos); put(pos, if (s0 <= frameEnd(pos) and s0 < m) argAt(0, s0) else Value.Null) }, positions)
            case "last_value"   => Vector.forEach(pos -> { let e0 = frameEnd(pos); put(pos, if (frameStart(pos) <= e0 and e0 >= 0) argAt(0, Int32.min(e0, m - 1)) else Value.Null) }, positions)
            case "nth_value"    => Vector.forEach(pos -> {
                let nth = Int64.clampToInt32(min = 1, max = Int32.maxValue(), intArg(1, pos, 1i64));
                let s0 = frameStart(pos);
                let target = s0 + nth - 1;
                put(pos, if (s0 <= frameEnd(pos) and target <= frameEnd(pos) and target < m) argAt(0, target) else Value.Null)
            }, positions)
            case _ => windowAggregate(spec, rowAt, frameStart, frameEnd, m, env, put)
        }

    ///
    /// An aggregate over each row's frame. When the frame always starts at
    /// the partition start, the accumulator is fed incrementally; otherwise
    /// it is rebuilt per row.
    ///
    def windowAggregate(spec: WinSpec, rowAt: Int32 -> Row, frameStart: Int32 -> Int32, frameEnd: Int32 -> Int32, m: Int32, env: Row, put: (Int32, Value) -> Unit \ ef): Unit \ {ef, Pager, Fail} =
        let agg = { name = spec#name, arg = match spec#args { case a :: _ => Some(a) case Nil => None }, distinct = false,
                    separator = match spec#args { case _ :: sep :: _ => Some(sep) case _ => None } };
        let aggSpec = if (spec#name == "count" and List.isEmpty(spec#args)) countStar() else agg;
        let positions = Vector.range(0, m);
        if (spec#frameStart == Frame.UnboundedPreceding) {
            // incremental: the frame end never moves backwards
            def go(pos, fed, state) = {
                if (pos >= m) ()
                else {
                    let e0 = Int32.min(frameEnd(pos), m - 1);
                    def feed(i, st) = if (i > e0) (i, st) else feed(i + 1, fst(step(aggSpec, st, rowAt(i), env)));
                    let (fed1, state1) = feed(fed, state);
                    put(pos, finish(fst(state1)));
                    go(pos + 1, fed1, state1)
                }
            };
            go(0, 0, initial(aggSpec))
        } else {
            Vector.forEach(pos -> {
                let s0 = Int32.max(0, frameStart(pos));
                let e0 = Int32.min(frameEnd(pos), m - 1);
                def feed(i, st) = if (i > e0) st else feed(i + 1, fst(step(aggSpec, st, rowAt(i), env)));
                put(pos, finish(fst(feed(s0, initial(aggSpec)))))
            }, positions)
        }

    ///
    /// The collation an expression sorts or groups under: an explicit or
    /// column collation, else BINARY.
    ///
    def collationFor(e: BExpr): Collation = match Plan.collationOf(e) {
        case Some((co, _)) => co
        case None          => Collation.Binary
    }

    def execProject(child: Plan, exprs: List[BExpr], env: Row): Unit \ {Emit[Row], Pager, Fail} =
        run {
            execute(child, env)
        } with handler Emit {
            def emit(row, k) = {
                Emit.emit(List.toVector(List.map(e -> eval(e, row, env), exprs)));
                k()
            }
        }

    def execDistinct(child: Plan, env: Row): Unit \ {Emit[Row], Pager, Fail} = region rc {
        let seen = MutSet.empty(rc);
        run {
            execute(child, env)
        } with handler Emit {
            def emit(row, k) = {
                let key = Vector.map(Eval.normalizeKey, row);
                if (MutSet.memberOf(key, seen)) () else { MutSet.add(key, seen); Emit.emit(row) };
                k()
            }
        }
    }

    def execLimit(child: Plan, limit: Option[BExpr], offset: Option[BExpr], env: Row): Unit \ {Emit[Row], Pager, Fail} = region rc {
        let max = match limit {
            case None => -1i64
            case Some(e) => match Eval.castInt(eval(e, Vector#{}, env)) {
                case Some(n) => if (n < 0i64) -1i64 else n
                case None    => Fail.fail(SqlError.Runtime("LIMIT must be an integer"))
            }
        };
        let skip = match offset {
            case None => 0i64
            case Some(e) => match Eval.castInt(eval(e, Vector#{}, env)) {
                case Some(n) => Int64.max(0i64, n)
                case None    => Fail.fail(SqlError.Runtime("OFFSET must be an integer"))
            }
        };
        let seen = Ref.fresh(rc, 0i64);
        let sent = Ref.fresh(rc, 0i64);
        run {
            execute(child, env)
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

    def countStar(): AggSpec = { name = "count", arg = None, distinct = false, separator = None }

    def relationWidth(rel: Relation): Int32 = match rel {
        case Relation.Base(t)       => Vector.length(t#columns) + 1
        case Relation.Derived(_, w) => w
        case Relation.Current(_, w) => w
        case Relation.Recursive(_, _, _, w, _, _) => w
    }

    ///
    /// Calls `f` on each row of `rel` reached through `access`, whose key
    /// expressions are evaluated over `outer`. A derived relation runs its
    /// plan; its rows carry no rowid.
    ///
    def accessRows(rel: Relation, access: Access, outer: Row, env: Row, f: Row -> Unit \ ef): Unit \ {ef, Pager, Fail} = match (rel, access) {
        case (Relation.Derived(sub, _), _) =>
            run {
                execute(sub, env)
            } with handler Emit {
                def emit(row, k) = { f(row); k() }
            }
        case (Relation.Current(base, w), _) =>
            if (Vector.length(env) >= base + w) f(Vector.slice(start = base, end = base + w, env))
            else Fail.fail(SqlError.Runtime("recursive table referenced outside its step"))
        case (Relation.Recursive(init, step, distinct, _, base, limit), _) => execRecursive(init, step, distinct, base, limit, env, f)
        case (Relation.Base(t), Access.Full) =>
            if (t#withoutRowid) BTree.forEachIndexEntry(t#rootPage, None, None, (entry, key) -> compareEntry(Vector#{}, entry, key), entry -> f(keyedRow(t, entry)))
            else BTree.forEachRow(t#rootPage, r -> f(toRow(t, fst(r), snd(r))))
        case (Relation.Base(t), Access.Rowid(key)) => match seekRow(t, eval(key, outer, env)) {
            case Some(row) => f(row)
            case None      => ()
        }
        case (Relation.Base(t), Access.IndexRange(ix, eqs, lo, hi, covering)) =>
            let affinities = Vector.toList(Vector.map(c -> Option.map(i -> (Vector.get(i, t#columns))#affinity, Schema.columnIndex(fst(c), t)) |> Option.getWithDefault(Affinity.BlobAffinity), ix#columns));
            let keyed = (i, e) -> Eval.applyAffinity(Option.getWithDefault(Affinity.BlobAffinity, List.nth(i, affinities)), eval(e, outer, env));
            let eqValues = List.mapWithIndex(keyed, eqs);
            // an equality with NULL matches nothing
            if (List.exists(v -> v == Value.Null, eqValues)) ()
            else {
                let n = List.length(eqs);
                let bound = b -> Option.map(p -> (List.append(eqValues, keyed(n, fst(p)) :: Nil), snd(p)), b);
                let lower = match bound(lo) { case Some(x) => Some(x) case None => if (n == 0) None else Some((eqValues, true)) };
                let upper = match bound(hi) { case Some(x) => Some(x) case None => if (n == 0) None else Some((eqValues, true)) };
                let colls = Vector.map(c -> Option.flatMap(Eval.collationFromName, c) |> Option.getWithDefault(Collation.Binary), ix#collations);
                BTree.forEachIndexEntry(ix#rootPage, lower, upper, (entry, key) -> compareEntry(colls, entry, key), entry -> {
                    if (ix#isTable) f(keyedRow(t, entry))
                    else if (covering) f(coveringRow(t, ix, entry))
                    else if (t#withoutRowid) {
                        // seek the table b-tree by the primary key the entry carries
                        let m = Vector.length(ix#columns);
                        let pk = Vector.toList(Vector.slice(start = m, end = m + ix#keyWidth, entry));
                        let pkColls = Vector.map(c -> Option.flatMap(Eval.collationFromName, c) |> Option.getWithDefault(Collation.Binary), Schema.primaryKeyCollations(t));
                        BTree.forEachIndexEntry(t#rootPage, Some((pk, true)), Some((pk, true)), (e2, k2) -> compareEntry(pkColls, e2, k2), e2 -> f(keyedRow(t, e2)))
                    }
                    else match Vector.last(entry) {
                        case Some(Value.Integer(rowid)) => match BTree.tableSeek(t#rootPage, rowid) {
                            case Some(payload) => f(toRow(t, rowid, payload))
                            case None => ()
                        }
                        case _ => Fail.corrupt("index ${ix#name} entry without a rowid")
                    }
                })
            }
    }

    ///
    /// Runs a recursive CTE the way SQLite does: the initial query fills a
    /// queue; each row taken from the front is a result and is handed to
    /// the step query as the recursive table's only row, whose results join
    /// the back of the queue. UNION (distinct) drops rows seen before. A
    /// LIMIT on the recursive SELECT stops it; otherwise `recursionGuard`
    /// rows is an error.
    ///
    def execRecursive(init: Plan, step: Plan, distinct: Bool, base: Int32, limit: Option[Int64], env: Row, f: Row -> Unit \ ef): Unit \ {ef, Pager, Fail} = region rc {
        let queue = MutDeque.empty(rc);
        let seen = MutSet.empty(rc);
        let offer = row -> {
            if (distinct) {
                let key = Vector.map(Eval.normalizeKey, row);
                if (MutSet.memberOf(key, seen)) () else { MutSet.add(key, seen); MutDeque.pushBack(row, queue) }
            } else MutDeque.pushBack(row, queue)
        };
        run {
            execute(init, env)
        } with handler Emit {
            def emit(row, k) = { offer(row); k() }
        };
        let cap = Option.getWithDefault(Plan.recursionGuard(), limit);
        let prefix = Vector.takeLeft(base, env);
        def loop(count) = match MutDeque.popFront(queue) {
            case None => ()
            case Some(row) =>
                if (count >= cap) {
                    if (Option.isEmpty(limit)) Fail.fail(SqlError.Runtime("recursive query produced more than ${cap} rows; add a LIMIT to its recursive SELECT")) else ()
                } else {
                    f(row);
                    run {
                        execute(step, Vector.append(prefix, row))
                    } with handler Emit {
                        def emit(r, k) = { offer(r); k() }
                    };
                    loop(count + 1i64)
                }
        };
        loop(0i64)
    }

    ///
    /// Compares an index entry with a key prefix, column by column.
    ///
    def compareEntry(colls: Vector[Collation], entry: Vector[Value], key: List[Value]): Comparison =
        def loop(i, rest) = match rest {
            case Nil => Comparison.EqualTo
            case k :: more =>
                let v = if (i < Vector.length(entry)) Vector.get(i, entry) else Value.Null;
                let co = if (i < Vector.length(colls)) Vector.get(i, colls) else Collation.Binary;
                match Eval.compareWith(co, v, k) {
                    case Comparison.EqualTo => loop(i + 1, more)
                    case c => c
                }
        };
        loop(0, key)

    def onHolds(on: Option[BExpr], row: Row, env: Row): Bool \ {Pager, Fail} = match on {
        case None    => true
        case Some(e) => Eval.truth(eval(e, row, env)) == Some(true)
    }

    ///
    /// The row of `t` whose rowid is `key`, after numeric affinity.
    ///
    def seekRow(t: Table, key: Value): Option[Row] \ {Pager, Fail} = match Eval.applyNumericAffinity(key) {
        case Value.Integer(rowid) => Option.map(payload -> toRow(t, rowid, payload), BTree.tableSeek(t#rootPage, rowid))
        case _ => None
    }

    ///
    /// A row of a WITHOUT ROWID table from its b-tree record, whose values
    /// are the primary-key columns first and the others in declaration
    /// order; the rowid slot stays NULL.
    ///
    def keyedRow(t: Table, entry: Vector[Value]): Row =
        let n = Vector.length(t#columns);
        let pkSlots = List.filterMap(c -> Schema.columnIndex(c, t), t#primaryKey);
        let others = List.filter(i -> not List.memberOf(i, pkSlots), List.range(0, n));
        let order = List.toVector(List.append(pkSlots, others));
        let at = i -> if (i < Vector.length(entry)) Vector.get(i, entry) else Value.Null;
        region rc {
            let out = Array.init(rc, _ -> Value.Null, n + 1);
            Vector.forEach(pos -> Array.put(realFix(t, Vector.get(pos, order), at(pos)), Vector.get(pos, order), out), Vector.range(0, Vector.length(order)));
            Array.toVector(out)
        }

    ///
    /// A row built from a covering index entry: indexed columns in their
    /// slots, the rowid (or primary key) the entry carries, NULL elsewhere.
    ///
    def coveringRow(t: Table, ix: Schema.Index, entry: Vector[Value]): Row =
        let n = Vector.length(t#columns);
        let m = Vector.length(ix#columns);
        let at = i -> if (i < Vector.length(entry)) Vector.get(i, entry) else Value.Null;
        region rc {
            let out = Array.init(rc, _ -> Value.Null, n + 1);
            Vector.forEach(i -> match Schema.columnIndex(fst(Vector.get(i, ix#columns)), t) {
                case Some(slot) => Array.put(realFix(t, slot, at(i)), slot, out)
                case None => ()
            }, Vector.range(0, m));
            if (t#withoutRowid)
                List.forEach(pr -> match Schema.columnIndex(snd(pr), t) {
                    case Some(slot) => Array.put(realFix(t, slot, at(m + fst(pr))), slot, out)
                    case None => ()
                }, List.zipWithIndex(t#primaryKey))
            else {
                let rowid = at(m);
                Array.put(rowid, n, out);
                Option.forEach(i -> Array.put(rowid, i, out), t#rowidAlias)
            };
            Array.toVector(out)
        }

    ///
    /// REAL-affinity columns store integral reals as integers; convert back.
    ///
    def realFix(t: Table, slot: Int32, v: Value): Value = match (v, (Vector.get(slot, t#columns))#affinity) {
        case (Value.Integer(i), Affinity.RealAffinity) => Value.Real(Int64.toFloat64(i))
        case _ => v
    }

    ///
    /// Builds a row from a table record: the columns (with the rowid in the
    /// alias column, missing trailing columns as NULL) followed by the rowid.
    /// SQLite stores an integral REAL as an integer in the record; columns
    /// with REAL affinity convert it back on read.
    ///
    def toRow(t: Table, rowid: Int64, payload: Vector[Int8]): Row \ Fail =
        let values = Record.decode(payload);
        let n = Vector.length(t#columns);
        Vector.init(i -> {
            if (i == n) Value.Integer(rowid)
            else if (Some(i) == t#rowidAlias) Value.Integer(rowid)
            else if (i < Vector.length(values)) {
                match (Vector.get(i, values), (Vector.get(i, t#columns))#affinity) {
                    case (Value.Integer(v), Affinity.RealAffinity) => Value.Real(Int64.toFloat64(v))
                    case (v, _) => v
                }
            }
            else Value.Null
        }, n + 1)

    // ---- aggregates ----------------------------------------------------

    def initial(spec: AggSpec): (Acc, Set[Value]) =
        let acc = match spec#name {
            case "count"        => Acc.Count(0i64)
            case "sum"          => Acc.Sum(None)
            case "total"        => Acc.Total(0.0f64)
            case "avg"          => Acc.Avg(0.0f64, 0i64)
            case "min"          => Acc.Min(Value.Null)
            case "max"          => Acc.Max(Value.Null)
            case _              => Acc.Concat(None)
        };
        (acc, Set.empty())

    ///
    /// Feeds one input row to an accumulator. Returns the new state, the
    /// DISTINCT set, and whether a min/max changed its extreme.
    ///
    def step(spec: AggSpec, state: (Acc, Set[Value]), row: Row, env: Row): ((Acc, Set[Value]), Bool) \ {Pager, Fail} =
        let (acc, seen) = state;
        match spec#arg {
            case None => ((Acc.Count(count(acc) + 1i64), seen), false)
            case Some(argE) =>
                let v = eval(argE, row, env);
                if (v == Value.Null) (state, false)
                else {
                    let key = Eval.normalizeKey(v);
                    if (spec#distinct and Set.memberOf(key, seen)) (state, false)
                    else {
                        let seen1 = if (spec#distinct) Set.insert(key, seen) else seen;
                        let (acc1, changed) = match acc {
                            case Acc.Count(n)    => (Acc.Count(n + 1i64), false)
                            case Acc.Sum(None)   => (Acc.Sum(Some(Eval.toNumeric(v))), false)
                            case Acc.Sum(Some(s)) => (Acc.Sum(Some(sumValues(s, Eval.toNumeric(v)))), false)
                            case Acc.Total(s)    => (Acc.Total(s + asFloat(v)), false)
                            case Acc.Avg(s, n)   => (Acc.Avg(s + asFloat(v), n + 1i64), false)
                            case Acc.Min(cur)    => if (cur == Value.Null or Eval.compareWith(collationFor(argE), v, cur) == Comparison.LessThan) (Acc.Min(v), true) else (acc, false)
                            case Acc.Max(cur)    => if (cur == Value.Null or Eval.compareWith(collationFor(argE), v, cur) == Comparison.GreaterThan) (Acc.Max(v), true) else (acc, false)
                            case Acc.Concat(cur) =>
                                let text = Option.getWithDefault("", Eval.toText(v));
                                let sep = match spec#separator {
                                    case Some(e) => Option.getWithDefault("", Eval.toText(eval(e, row, env)))
                                    case None    => ","
                                };
                                (Acc.Concat(Some(match cur { case Some(s) => s + sep + text case None => text })), false)
                        };
                        ((acc1, seen1), changed)
                    }
                }
        }

    def count(acc: Acc): Int64 = match acc {
        case Acc.Count(n) => n
        case _            => 0i64
    }

    def asFloat(v: Value): Float64 = match Eval.toNumeric(v) {
        case Value.Integer(i) => Int64.toFloat64(i)
        case Value.Real(r)    => r
        case _                => 0.0f64
    }

    ///
    /// `sum()` stays an integer while every input is an integer and fails on
    /// overflow, as SQLite does; a real makes the sum real.
    ///
    def sumValues(a: Value, b: Value): Value \ Fail = match (a, b) {
        case (Value.Integer(_), Value.Integer(_)) => match Eval.add(a, b) {
            case Value.Integer(s) => Value.Integer(s)
            case _ => Fail.fail(SqlError.Runtime("integer overflow"))
        }
        case _ => Value.Real(asFloat(a) + asFloat(b))
    }

    def finish(acc: Acc): Value = match acc {
        case Acc.Count(n)      => Value.Integer(n)
        case Acc.Sum(None)     => Value.Null
        case Acc.Sum(Some(s))  => s
        case Acc.Total(s)      => Value.Real(s)
        case Acc.Avg(_, 0i64)  => Value.Null
        case Acc.Avg(s, n)     => Value.Real(s / Int64.toFloat64(n))
        case Acc.Min(v)        => v
        case Acc.Max(v)        => v
        case Acc.Concat(None)  => Value.Null
        case Acc.Concat(Some(s)) => Value.Text(s)
    }

    // ---- expressions ---------------------------------------------------

    ///
    /// Orders by each key in turn: NULLs go where the NULLS FIRST flag says,
    /// other values compare under the key's collation, reversed for DESC.
    ///
    def compareKeys(flags: List[(Bool, Bool, Collation)], a: List[Value], b: List[Value]): Comparison = match (flags, a, b) {
        case ((asc, nullsFirst, co) :: rest, x :: xs, y :: ys) =>
            let c = match (x, y) {
                case (Value.Null, Value.Null) => Comparison.EqualTo
                case (Value.Null, _) => if (nullsFirst) Comparison.LessThan else Comparison.GreaterThan
                case (_, Value.Null) => if (nullsFirst) Comparison.GreaterThan else Comparison.LessThan
                case _ => { let c0 = Eval.compareWith(co, x, y); if (asc) c0 else Eval.flip(c0) }
            };
            if (c == Comparison.EqualTo) compareKeys(rest, xs, ys) else c
        case _ => Comparison.EqualTo
    }

    ///
    /// Evaluates a bound expression against a row and the environment row
    /// of the enclosing queries. The bigger cases live in their own
    /// functions to keep each JVM method small.
    ///
    pub def eval(e: BExpr, row: Row, env: Row): Value \ {Pager, Fail} = match e {
        case BExpr.Lit(v)      => v
        case BExpr.Col(i, _)   => if (i < Vector.length(row)) Vector.get(i, row) else Value.Null
        case BExpr.Env(i, _)   => if (i < Vector.length(env)) Vector.get(i, env) else Value.Null
        case BExpr.Unary(op, a) => match op {
            case UnOp.Neg => Eval.negate(eval(a, row, env))
            case UnOp.Pos => eval(a, row, env)
            case UnOp.Not => Eval.ofTruth(Option.map(b -> not b, Eval.truth(eval(a, row, env))))
        }
        case BExpr.Binary(op, a, b)        => evalBinary(op, a, b, row, env)
        case BExpr.Like(neg, a, p, esc)    => evalLike(neg, a, p, esc, row, env)
        case BExpr.In(neg, a, xs)          => evalIn(neg, a, xs, row, env)
        case BExpr.Between(neg, a, lo, hi) => evalBetween(neg, a, lo, hi, row, env)
        case BExpr.Case(base, whens, els)  => evalCase(base, whens, els, row, env)
        case BExpr.Cast(a, aff)            => Eval.cast(aff, eval(a, row, env))
        case BExpr.Call(f, args)           => Eval.callFunction(f, List.map(x -> eval(x, row, env), args))
        case BExpr.InSet(neg, a, aff, values) => inValues(neg, exprAffinity(a), a, row, env, Some(aff), values)
        case BExpr.InSub(neg, a, sub, aff, _) => inValues(neg, exprAffinity(a), a, row, env, Some(aff), firstColumn(subRows(sub, row, env)))
        case BExpr.ExistsSub(neg, sub, _)  => Eval.ofBool(not List.isEmpty(subRows(sub, row, env)) != neg)
        case BExpr.ScalarSub(sub, _)       => firstValue(subRows(sub, row, env))
        case BExpr.Collate(a, _, _)        => eval(a, row, env)
        case BExpr.WinRef(_)               => bug!("unresolved window function placeholder")
        case BExpr.Glob(neg, a, p)         => match (Eval.toText(eval(a, row, env)), Eval.toText(eval(p, row, env))) {
            case (Some(subject), Some(pattern)) => Eval.ofBool(Eval.glob(pattern, subject) != neg)
            case _ => Value.Null
        }
    }

    ///
    /// Runs a subquery with the current row appended to the environment.
    ///
    def subRows(sub: Plan, row: Row, env: Row): List[Row] \ {Pager, Fail} = runPlan(sub, Vector.append(env, row))

    def evalBinary(op: BinOp, a: BExpr, b: BExpr, row: Row, env: Row): Value \ {Pager, Fail} = match op {
        case BinOp.And => match Eval.truth(eval(a, row, env)) {
            case Some(false) => Eval.ofBool(false)
            case l => match Eval.truth(eval(b, row, env)) {
                case Some(false) => Eval.ofBool(false)
                case Some(true)  => Eval.ofTruth(l)
                case None        => Value.Null
            }
        }
        case BinOp.Or => match Eval.truth(eval(a, row, env)) {
            case Some(true) => Eval.ofBool(true)
            case l => match Eval.truth(eval(b, row, env)) {
                case Some(true)  => Eval.ofBool(true)
                case Some(false) => Eval.ofTruth(l)
                case None        => Value.Null
            }
        }
        case _ =>
            let x = eval(a, row, env);
            let y = eval(b, row, env);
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
    }

    def evalLike(neg: Bool, a: BExpr, p: BExpr, esc: Option[BExpr], row: Row, env: Row): Value \ {Pager, Fail} =
        let subject = eval(a, row, env);
        let pattern = eval(p, row, env);
        let escape = match esc {
            case None => None
            case Some(x) => match Eval.toText(eval(x, row, env)) {
                case Some(s) if String.length(s) == 1 => Some(String.charAt(0, s))
                case _ => Fail.fail(SqlError.Runtime("ESCAPE expression must be a single character"))
            }
        };
        match (Eval.toText(subject), Eval.toText(pattern)) {
            case (Some(s), Some(pt)) => Eval.ofBool(Eval.like(pt, s, escape) != neg)
            case _ => Value.Null
        }

    def evalIn(neg: Bool, a: BExpr, xs: List[BExpr], row: Row, env: Row): Value \ {Pager, Fail} =
        let x = eval(a, row, env);
        if (x == Value.Null) Value.Null
        else {
            def loop(rest, sawNull) = match rest {
                case Nil => if (sawNull) Value.Null else Eval.ofBool(neg)
                case c :: more =>
                    let y = eval(c, row, env);
                    if (y == Value.Null) loop(more, true)
                    else if (Eval.compareWith(Plan.comparisonCollation(a, c), coerce(a, c, x), coerce(c, a, y)) == Comparison.EqualTo) Eval.ofBool(not neg)
                    else loop(more, sawNull)
            };
            loop(xs, false)
        }

    def evalBetween(neg: Bool, a: BExpr, lo: BExpr, hi: BExpr, row: Row, env: Row): Value \ {Pager, Fail} =
        let x = eval(a, row, env);
        let ge = compareOp(BinOp.Ge, a, lo, x, eval(lo, row, env));
        let le = compareOp(BinOp.Le, a, hi, x, eval(hi, row, env));
        let both = match (Eval.truth(ge), Eval.truth(le)) {
            case (Some(false), _) => Some(false)
            case (_, Some(false)) => Some(false)
            case (Some(true), Some(true)) => Some(true)
            case _ => None
        };
        Eval.ofTruth(Option.map(b -> b != neg, both))

    def evalCase(base: Option[BExpr], whens: List[(BExpr, BExpr)], els: Option[BExpr], row: Row, env: Row): Value \ {Pager, Fail} =
        let test = match base {
            case Some(b) => {
                let bv = eval(b, row, env);
                (w -> Eval.compare(bv, eval(w, row, env)) == Comparison.EqualTo)
            }
            case None => (w -> Eval.truth(eval(w, row, env)) == Some(true))
        };
        def loop(rest) = match rest {
            case Nil => match els { case Some(x) => eval(x, row, env) case None => Value.Null }
            case (w, t) :: more => if (test(w)) eval(t, row, env) else loop(more)
        };
        loop(whens)

    ///
    /// `x [NOT] IN (values)` with three-valued logic: NULL subject gives NULL;
    /// a match gives true; otherwise NULL if the set held a NULL, else false.
    ///
    def inValues(neg: Bool, lhsAff: Option[Affinity], a: BExpr, row: Row, env: Row, rhsAff: Option[Affinity], values: List[Value]): Value \ {Pager, Fail} =
        let x = eval(a, row, env);
        if (x == Value.Null) Value.Null
        else {
            let xc = coerceValue(lhsAff, rhsAff, x);
            let co = collationFor(a);
            def loop(rest, sawNull) = match rest {
                case Nil => if (sawNull) Value.Null else Eval.ofBool(neg)
                case y :: more =>
                    if (y == Value.Null) loop(more, true)
                    else if (Eval.compareWith(co, xc, coerceValue(rhsAff, lhsAff, y)) == Comparison.EqualTo) Eval.ofBool(not neg)
                    else loop(more, sawNull)
            };
            loop(values, false)
        }

    def exprAffinity(e: BExpr): Option[Affinity] = affinityOf(e)

    ///
    /// A comparison operator with SQLite's affinity rules applied to the operands.
    ///
    def compareOp(op: BinOp, a: BExpr, b: BExpr, x: Value, y: Value): Value =
        if (x == Value.Null or y == Value.Null) Value.Null
        else {
            let c = Eval.compareWith(Plan.comparisonCollation(a, b), coerce(a, b, x), coerce(b, a, y));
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
    def coerce(self: BExpr, other: BExpr, value: Value): Value = coerceValue(affinityOf(self), affinityOf(other), value)

    def coerceValue(self: Option[Affinity], other: Option[Affinity], value: Value): Value = match (self, other) {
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
        case BExpr.Col(_, aff)      => Some(aff)
        case BExpr.Env(_, aff)      => Some(aff)
        case BExpr.Cast(_, aff)     => Some(aff)
        case BExpr.Collate(a, _, _) => affinityOf(a)
        case _                      => None
    }

}
