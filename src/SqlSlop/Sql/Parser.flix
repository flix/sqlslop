///
/// Recursive-descent parser for the supported subset of SQL.
///
/// Precedence, lowest to highest: OR; AND; NOT; comparison-level operators
/// (=, !=, IS, IN, LIKE, BETWEEN, IS NULL); < <= > >=; + -; * / %; ||;
/// unary + -.
///
pub mod SqlSlop.Sql.Parser {

    use SqlSlop.Fail.Fail
    use SqlSlop.SqlError.SqlError
    use SqlSlop.Sql.Ast.BinOp
    use SqlSlop.Sql.Ast.ColumnDef
    use SqlSlop.Sql.Ast.Cte
    use SqlSlop.Sql.Ast.CompoundOp
    use SqlSlop.Sql.Ast.CompoundTerm
    use SqlSlop.Sql.Ast.CreateIndex
    use SqlSlop.Sql.Ast.CreateTable
    use SqlSlop.Sql.Ast.CreateView
    use SqlSlop.Sql.Ast.Expr
    use SqlSlop.Sql.Ast.FrameBound
    use SqlSlop.Sql.Ast.Join
    use SqlSlop.Sql.Ast.JoinKind
    use SqlSlop.Sql.Ast.ResultColumn
    use SqlSlop.Sql.Ast.Select
    use SqlSlop.Sql.Ast.Stmt
    use SqlSlop.Sql.Ast.TableRef
    use SqlSlop.Sql.Ast.TableSource
    use SqlSlop.Sql.Ast.UnOp
    use SqlSlop.Sql.Ast.WindowSpec
    use SqlSlop.Sql.Cursor
    use SqlSlop.Sql.Cursor.Cursor
    use SqlSlop.Sql.Lexer
    use SqlSlop.Sql.Ast
    use SqlSlop.Sql.Token
    use SqlSlop.Sql.Token.Token
    use SqlSlop.Value.Value

    ///
    /// Parses one statement, optionally terminated by `;`.
    ///
    pub def parseStatement(sql: String): Stmt \ Fail =
        Cursor.runWith(sql, Lexer.tokenize(sql), () -> {
            let s = statement();
            let _ = acceptSym(";");
            expectEof();
            s
        })

    ///
    /// Parses a SELECT statement.
    ///
    pub def parseSelect(sql: String): Select \ Fail = match parseStatement(sql) {
        case Stmt.Select(s) => s
        case _              => Fail.fail(SqlError.Parse("expected a SELECT statement", 0))
    }

    ///
    /// Parses a stand-alone expression.
    ///
    pub def parseExpr(sql: String): Expr \ Fail =
        Cursor.runWith(sql, Lexer.tokenize(sql), () -> {
            let e = expr();
            expectEof();
            e
        })

    // ---- token helpers -------------------------------------------------

    def failHere(msg: String): Void \ {Cursor, Fail} = Fail.fail(SqlError.Parse(msg, Cursor.position()))

    def peekIs(kw: String): Bool \ Cursor = Token.isWord(kw, Cursor.peek())

    def peekIsAt(k: Int32, kw: String): Bool \ Cursor = Token.isWord(kw, Cursor.peekAt(k))

    def accept(kw: String): Bool \ Cursor =
        if (peekIs(kw)) { Cursor.advance(); true } else false

    def expect(kw: String): Unit \ {Cursor, Fail} =
        if (accept(kw)) () else failHere("expected ${kw}, found ${Token.describe(Cursor.peek())}")

    def peekSym(s: String): Bool \ Cursor = Cursor.peek() == Token.Sym(s)

    def acceptSym(s: String): Bool \ Cursor =
        if (peekSym(s)) { Cursor.advance(); true } else false

    def expectSym(s: String): Unit \ {Cursor, Fail} =
        if (acceptSym(s)) () else failHere("expected '${s}', found ${Token.describe(Cursor.peek())}")

    def expectEof(): Unit \ {Cursor, Fail} = match Cursor.peek() {
        case Token.Eof => ()
        case t         => failHere("unexpected ${Token.describe(t)}")
    }

    ///
    /// An identifier: a quoted name or a bare word that is not reserved.
    ///
    def identifier(): String \ {Cursor, Fail} = match Cursor.peek() {
        case Token.Quoted(s)                              => { Cursor.advance(); s }
        case Token.Word(w) if not SqlSlop.Sql.isReserved(w) => { Cursor.advance(); w }
        case t => failHere("expected an identifier, found ${Token.describe(t)}")
    }

    ///
    /// Any word or quoted name, reserved or not (constraint and collation names).
    ///
    def anyName(): String \ {Cursor, Fail} = match Cursor.peek() {
        case Token.Quoted(s) => { Cursor.advance(); s }
        case Token.Word(w)   => { Cursor.advance(); w }
        case t => failHere("expected a name, found ${Token.describe(t)}")
    }

    def startsIdentifier(): Bool \ Cursor = match Cursor.peek() {
        case Token.Quoted(_) => true
        case Token.Word(w)   => not SqlSlop.Sql.isReserved(w)
        case _               => false
    }

    // ---- statements ----------------------------------------------------

    def statement(): Stmt \ {Cursor, Fail} =
        if (peekIs("SELECT") or peekIs("VALUES") or peekIs("WITH")) Stmt.Select(selectStmt())
        else if (peekIs("CREATE")) create()
        else failHere("expected SELECT or CREATE, found ${Token.describe(Cursor.peek())}")

    ///
    /// A full SELECT: one or more cores joined by set operators, then the
    /// ORDER BY and LIMIT that apply to the whole.
    ///
    def selectStmt(): Select \ {Cursor, Fail} =
        let (withRecursive, ctes) =
            if (accept("WITH")) {
                let r = accept("RECURSIVE");
                (r, commaList(cte))
            } else (false, Nil);
        let (first, firstTerms) = selectCore();
        def more(acc) = {
            let op =
                if (accept("UNION")) Some(if (accept("ALL")) CompoundOp.UnionAll else CompoundOp.Union)
                else if (accept("INTERSECT")) Some(CompoundOp.Intersect)
                else if (accept("EXCEPT")) Some(CompoundOp.Except)
                else None;
            match op {
                case None => List.reverse(acc)
                case Some(o) =>
                    let (core, terms) = selectCore();
                    if (not List.isEmpty(core#compounds)) failHere("unexpected nested compound")
                    else more(List.append(List.reverse(terms), CompoundTerm.Term(o, core) :: acc))
            }
        };
        let terms = List.append(firstTerms, more(Nil));
        let orderBy = if (accept("ORDER")) { expect("BY"); commaList(orderingTerm) } else Nil;
        let (limit, offset) =
            if (accept("LIMIT")) {
                let firstE = expr();
                if (accept("OFFSET")) (Some(firstE), Some(expr()))
                else if (acceptSym(",")) { let count = expr(); (Some(count), Some(firstE)) }
                else (Some(firstE), None)
            } else (None, None);
        { distinct = first#distinct, columns = first#columns, source = first#source, filter = first#filter, groupBy = first#groupBy,
          having = first#having, orderBy = orderBy, limit = limit, offset = offset, compounds = terms, ctes = ctes, withRecursive = withRecursive,
          windows = first#windows }

    ///
    /// `name [(cols)] AS (select)`
    ///
    def cte(): Cte \ {Cursor, Fail} =
        let name = identifier();
        let columns = if (acceptSym("(")) { let cs = commaList(identifier); expectSym(")"); cs } else Nil;
        expect("AS");
        expectSym("(");
        let body = selectStmt();
        expectSym(")");
        Cte.Cte(name, columns, body)

    ///
    /// One SELECT core (no ORDER BY / LIMIT), or a VALUES list desugared to
    /// a one-row SELECT with columns `column1..n` plus UNION ALL terms for
    /// the remaining rows. Returns the core and those extra terms.
    ///
    def selectCore(): (Select, List[CompoundTerm]) \ {Cursor, Fail} =
        if (accept("VALUES")) {
            let rows = commaList(() -> {
                expectSym("(");
                let es = commaList(expr);
                expectSym(")");
                es
            });
            let n = match List.head(rows) { case Some(r) => List.length(r) case None => 0 };
            let toSelect = es -> {
                if (List.length(es) != n) failHere("all VALUES must have the same number of terms")
                else {
                    let cols = List.mapWithIndex((i, e) -> ResultColumn.Col(e, Some("column${i + 1}"), Ast.exprToSql(e)), es);
                    { distinct = false, columns = cols, source = None, filter = None, groupBy = Nil, having = None,
                      orderBy = Nil, limit = None, offset = None, compounds = Nil, ctes = Nil, withRecursive = false, windows = Nil }
                }
            };
            match rows {
                case Nil => failHere("expected a row after VALUES")
                case r :: rest => (toSelect(r), List.map(es -> CompoundTerm.Term(CompoundOp.UnionAll, toSelect(es)), rest))
            }
        } else {
            expect("SELECT");
            let distinct = accept("DISTINCT");
            let _ = accept("ALL");
            let columns = commaList(resultColumn);
            let source = if (accept("FROM")) Some((tableRef(), joins(Nil))) else None;
            let filter = if (accept("WHERE")) Some(expr()) else None;
            let groupBy = if (accept("GROUP")) { expect("BY"); commaList(expr) } else Nil;
            let having = if (accept("HAVING")) Some(expr()) else None;
            let windows = if (accept("WINDOW")) commaList(() -> {
                let name = identifier();
                expect("AS");
                expectSym("(");
                let w = windowSpec();
                expectSym(")");
                (name, w)
            }) else Nil;
            ({ distinct = distinct, columns = columns, source = source, filter = filter, groupBy = groupBy,
               having = having, orderBy = Nil, limit = None, offset = None, compounds = Nil, ctes = Nil, withRecursive = false, windows = windows }, Nil)
        }

    def resultColumn(): ResultColumn \ {Cursor, Fail} =
        if (acceptSym("*")) ResultColumn.AllOf(None)
        else if (startsIdentifier() and Cursor.peekAt(1) == Token.Sym(".") and Cursor.peekAt(2) == Token.Sym("*")) {
            let t = identifier();
            Cursor.advance();
            Cursor.advance();
            ResultColumn.AllOf(Some(t))
        } else {
            let start = Cursor.position();
            let e = expr();
            let text = Cursor.source(start, Cursor.lastEnd());
            let asName =
                if (accept("AS")) Some(identifier())
                else if (startsIdentifier()) Some(identifier())
                else None;
            ResultColumn.Col(e, asName, text)
        }

    ///
    /// A table or view name, or a parenthesised SELECT, with an optional alias.
    ///
    def tableRef(): TableRef \ {Cursor, Fail} =
        let source =
            if (acceptSym("(")) {
                if (peekIs("SELECT") or peekIs("VALUES") or peekIs("WITH")) {
                    let q = selectStmt();
                    expectSym(")");
                    TableSource.Derived(q)
                } else failHere("expected SELECT after '(' in FROM")
            } else TableSource.Named(qualifiedName());
        let asName =
            if (accept("AS")) Some(identifier())
            else if (startsIdentifier()) Some(identifier())
            else None;
        { source = source, asName = asName }

    def joins(acc: List[Join]): List[Join] \ {Cursor, Fail} =
        if (acceptSym(",")) joins(({ kind = JoinKind.Cross, table = tableRef(), on = None, usingCols = Nil, natural = false }) :: acc)
        else {
            let natural = accept("NATURAL");
            let kind =
                if (accept("LEFT")) { let _ = accept("OUTER"); Some(JoinKind.Left) }
                else if (accept("RIGHT")) { let _ = accept("OUTER"); Some(JoinKind.Right) }
                else if (accept("FULL")) { let _ = accept("OUTER"); Some(JoinKind.Full) }
                else if (accept("INNER")) Some(JoinKind.Inner)
                else if (accept("CROSS")) Some(JoinKind.Cross)
                else if (peekIs("JOIN")) Some(JoinKind.Inner)
                else None;
            match kind {
                case None => if (natural) failHere("expected JOIN after NATURAL") else List.reverse(acc)
                case Some(k) =>
                    expect("JOIN");
                    let t = tableRef();
                    let on = if (accept("ON")) Some(expr()) else None;
                    let usingCols =
                        if (Option.isEmpty(on) and accept("USING")) {
                            expectSym("(");
                            let cols = commaList(identifier);
                            expectSym(")");
                            cols
                        } else Nil;
                    if (natural and (not Option.isEmpty(on) or not List.isEmpty(usingCols))) failHere("a NATURAL join may not have an ON or USING clause")
                    else joins(({ kind = k, table = t, on = on, usingCols = usingCols, natural = natural }) :: acc)
            }
        }

    def orderingTerm(): (Expr, Bool, Option[Bool]) \ {Cursor, Fail} =
        let e = expr();
        let asc = if (accept("DESC")) false else { let _ = accept("ASC"); true };
        let nulls =
            if (accept("NULLS")) {
                if (accept("FIRST")) Some(true)
                else if (accept("LAST")) Some(false)
                else failHere("expected FIRST or LAST after NULLS")
            } else None;
        (e, asc, nulls)

    def commaList(item: Unit -> a \ ef): List[a] \ {ef, Cursor} =
        def loop(acc) = {
            let x = item();
            if (acceptSym(",")) loop(x :: acc) else List.reverse(x :: acc)
        };
        loop(Nil)

    // ---- expressions ---------------------------------------------------

    pub def expr(): Expr \ {Cursor, Fail} = orExpr()

    def orExpr(): Expr \ {Cursor, Fail} =
        def loop(l) = if (accept("OR")) loop(Expr.Binary(BinOp.Or, l, andExpr())) else l;
        loop(andExpr())

    def andExpr(): Expr \ {Cursor, Fail} =
        def loop(l) = if (accept("AND")) loop(Expr.Binary(BinOp.And, l, notExpr())) else l;
        loop(notExpr())

    def notExpr(): Expr \ {Cursor, Fail} =
        if (peekIs("NOT") and peekIsAt(1, "EXISTS")) {
            Cursor.advance();
            match primary() {
                case Expr.Exists(false, q) => Expr.Exists(true, q)
                case other => Expr.Unary(UnOp.Not, other)
            }
        }
        else if (accept("NOT")) Expr.Unary(UnOp.Not, notExpr()) else equality()

    def equality(): Expr \ {Cursor, Fail} =
        def loop(l) = {
            if (acceptSym("=") or acceptSym("==")) loop(Expr.Binary(BinOp.Eq, l, comparison()))
            else if (acceptSym("!=") or acceptSym("<>")) loop(Expr.Binary(BinOp.Ne, l, comparison()))
            else if (accept("IS")) {
                let op =
                    if (accept("NOT")) { if (accept("DISTINCT")) { expect("FROM"); BinOp.Is } else BinOp.IsNot }
                    else if (accept("DISTINCT")) { expect("FROM"); BinOp.IsNot }
                    else BinOp.Is;
                loop(Expr.Binary(op, l, comparison()))
            }
            else if (accept("ISNULL")) loop(Expr.Binary(BinOp.Is, l, Expr.Lit(Value.Null)))
            else if (accept("NOTNULL")) loop(Expr.Binary(BinOp.IsNot, l, Expr.Lit(Value.Null)))
            else if (peekIs("NOT") and peekIsAt(1, "NULL")) {
                Cursor.advance();
                Cursor.advance();
                loop(Expr.Binary(BinOp.IsNot, l, Expr.Lit(Value.Null)))
            }
            else {
                let neg = peekIs("NOT") and (peekIsAt(1, "IN") or peekIsAt(1, "LIKE") or peekIsAt(1, "BETWEEN") or peekIsAt(1, "GLOB"));
                if (neg) Cursor.advance() else ();
                if (accept("IN")) {
                    expectSym("(");
                    if (peekIs("SELECT")) {
                        let q = selectStmt();
                        expectSym(")");
                        loop(Expr.InSelect(neg, l, q))
                    } else {
                        let xs = if (acceptSym(")")) Nil else { let l2 = commaList(expr); expectSym(")"); l2 };
                        loop(Expr.In(neg, l, xs))
                    }
                }
                else if (accept("LIKE")) {
                    let p = comparison();
                    let esc = if (accept("ESCAPE")) Some(comparison()) else None;
                    loop(Expr.Like(neg, l, p, esc))
                }
                else if (accept("BETWEEN")) {
                    let lo = comparison();
                    expect("AND");
                    let hi = comparison();
                    loop(Expr.Between(neg, l, lo, hi))
                }
                else if (accept("GLOB")) loop(Expr.Glob(neg, l, comparison()))
                else if (neg) failHere("expected IN, LIKE or BETWEEN after NOT")
                else l
            }
        };
        loop(comparison())

    def comparison(): Expr \ {Cursor, Fail} =
        def loop(l) = {
            if (acceptSym("<")) loop(Expr.Binary(BinOp.Lt, l, additive()))
            else if (acceptSym("<=")) loop(Expr.Binary(BinOp.Le, l, additive()))
            else if (acceptSym(">")) loop(Expr.Binary(BinOp.Gt, l, additive()))
            else if (acceptSym(">=")) loop(Expr.Binary(BinOp.Ge, l, additive()))
            else l
        };
        loop(additive())

    def additive(): Expr \ {Cursor, Fail} =
        def loop(l) = {
            if (acceptSym("+")) loop(Expr.Binary(BinOp.Add, l, term()))
            else if (acceptSym("-")) loop(Expr.Binary(BinOp.Sub, l, term()))
            else l
        };
        loop(term())

    def term(): Expr \ {Cursor, Fail} =
        def loop(l) = {
            if (acceptSym("*")) loop(Expr.Binary(BinOp.Mul, l, concat()))
            else if (acceptSym("/")) loop(Expr.Binary(BinOp.Div, l, concat()))
            else if (acceptSym("%")) loop(Expr.Binary(BinOp.Mod, l, concat()))
            else l
        };
        loop(concat())

    def concat(): Expr \ {Cursor, Fail} =
        def loop(l) = if (acceptSym("||")) loop(Expr.Binary(BinOp.Concat, l, collated())) else l;
        loop(collated())

    ///
    /// A unary expression with any number of trailing COLLATE clauses.
    ///
    def collated(): Expr \ {Cursor, Fail} =
        def loop(e) = if (accept("COLLATE")) loop(Expr.Collate(e, anyName())) else e;
        loop(unary())

    def unary(): Expr \ {Cursor, Fail} =
        if (acceptSym("-")) Expr.Unary(UnOp.Neg, unary())
        else if (acceptSym("+")) Expr.Unary(UnOp.Pos, unary())
        else primary()

    def primary(): Expr \ {Cursor, Fail} =
        let nextIsParen = Cursor.peekAt(1) == Token.Sym("(");
        let nextIsSelect = Token.isWord("SELECT", Cursor.peekAt(1));
        match Cursor.peek() {
        case Token.IntLit(i)  => { Cursor.advance(); Expr.Lit(Value.Integer(i)) }
        case Token.RealLit(r) => { Cursor.advance(); Expr.Lit(Value.Real(r)) }
        case Token.StrLit(s)  => { Cursor.advance(); Expr.Lit(Value.Text(s)) }
        case Token.BlobLit(b) => { Cursor.advance(); Expr.Lit(Value.Blob(b)) }
        case Token.Sym("(") if nextIsSelect => {
            Cursor.advance();
            let q = selectStmt();
            expectSym(")");
            Expr.Scalar(q)
        }
        case Token.Sym("(")   => {
            Cursor.advance();
            let e = expr();
            expectSym(")");
            e
        }
        case Token.Word(w) if String.toUpperCase(w) == "EXISTS" and nextIsParen => {
            Cursor.advance();
            expectSym("(");
            let q = selectStmt();
            expectSym(")");
            Expr.Exists(false, q)
        }
        case Token.Word(w) if String.toUpperCase(w) == "NULL" => { Cursor.advance(); Expr.Lit(Value.Null) }
        case Token.Word(w) if String.toUpperCase(w) == "CASE" => { Cursor.advance(); caseExpr() }
        case Token.Word(w) if String.toUpperCase(w) == "CAST" => {
            Cursor.advance();
            expectSym("(");
            let e = expr();
            expect("AS");
            let t = typeName();
            expectSym(")");
            Expr.Cast(e, t)
        }
        case Token.Word(w) if nextIsParen => { Cursor.advance(); call(w) }
        case Token.Quoted(w) if nextIsParen => { Cursor.advance(); call(w) }
        case Token.Word(w) if SqlSlop.Sql.isReserved(w) => failHere("unexpected keyword '${w}'")
        case Token.Word(_) => columnRef()
        case Token.Quoted(_) => columnRef()
        case t => failHere("expected an expression, found ${Token.describe(t)}")
        }

    def columnRef(): Expr \ {Cursor, Fail} =
        let first = identifier();
        if (acceptSym(".")) {
            if (acceptSym("*")) Expr.Star(Some(first)) else Expr.Column(Some(first), identifier())
        } else Expr.Column(None, first)

    def call(name: String): Expr \ {Cursor, Fail} =
        expectSym("(");
        let plain =
            if (acceptSym("*")) { expectSym(")"); Expr.Call(name, false, Expr.Star(None) :: Nil) }
            else {
                let distinct = accept("DISTINCT");
                let args = if (acceptSym(")")) Nil else { let xs = commaList(expr); expectSym(")"); xs };
                Expr.Call(name, distinct, args)
            };
        if (peekIs("FILTER")) failHere("FILTER clauses on aggregates are not supported")
        else if (accept("OVER")) {
            let spec =
                if (acceptSym("(")) { let w = windowSpec(); expectSym(")"); w }
                else emptyWindow(Some(identifier()));
            match plain {
                case Expr.Call(f, false, args) => Expr.Window(f, args, spec)
                case _ => failHere("DISTINCT is not allowed in a window function")
            }
        }
        else plain

    def emptyWindow(base: Option[String]): WindowSpec =
        { baseName = base, partitionBy = Nil, orderBy = Nil, rows = false,
          frameStart = FrameBound.UnboundedPreceding, frameEnd = FrameBound.CurrentRow, explicitFrame = false }

    ///
    /// `[base-name] [PARTITION BY e, …] [ORDER BY terms] [ROWS|RANGE frame]`
    ///
    def windowSpec(): WindowSpec \ {Cursor, Fail} =
        let base = if (startsIdentifier() and not peekIs("PARTITION") and not peekIs("ORDER") and not peekIs("ROWS") and not peekIs("RANGE") and not peekIs("GROUPS")) Some(identifier()) else None;
        let partitionBy = if (accept("PARTITION")) { expect("BY"); commaList(expr) } else Nil;
        let orderBy = if (accept("ORDER")) { expect("BY"); commaList(orderingTerm) } else Nil;
        let (rows, start, end, explicit) =
            if (peekIs("GROUPS")) failHere("GROUPS frames are not supported")
            else if (accept("ROWS") or peekIs("RANGE")) {
                let isRows = not accept("RANGE");
                let bound = () -> {
                    if (accept("UNBOUNDED")) { if (accept("PRECEDING")) FrameBound.UnboundedPreceding else { expect("FOLLOWING"); FrameBound.UnboundedFollowing } }
                    else if (accept("CURRENT")) { expect("ROW"); FrameBound.CurrentRow }
                    else { let e = expr(); if (accept("PRECEDING")) FrameBound.Preceding(e) else { expect("FOLLOWING"); FrameBound.Following(e) } }
                };
                let (st, en) = if (accept("BETWEEN")) { let a = bound(); expect("AND"); let b = bound(); (a, b) } else (bound(), FrameBound.CurrentRow);
                if (peekIs("EXCLUDE")) failHere("EXCLUDE clauses are not supported") else (isRows, st, en, true)
            } else (false, FrameBound.UnboundedPreceding, FrameBound.CurrentRow, false);
        { baseName = base, partitionBy = partitionBy, orderBy = orderBy, rows = rows, frameStart = start, frameEnd = end, explicitFrame = explicit }

    def caseExpr(): Expr \ {Cursor, Fail} =
        let base = if (peekIs("WHEN")) None else Some(expr());
        def whens(acc) = {
            if (accept("WHEN")) {
                let w = expr();
                expect("THEN");
                let t = expr();
                whens((w, t) :: acc)
            } else List.reverse(acc)
        };
        let ws = whens(Nil);
        if (List.isEmpty(ws)) failHere("CASE needs at least one WHEN")
        else {
            let els = if (accept("ELSE")) Some(expr()) else None;
            expect("END");
            Expr.Case(base, ws, els)
        }

    ///
    /// A type name: one or more words, optionally followed by `(n)` or `(n, m)`,
    /// rendered as written but without spaces around the parentheses.
    ///
    def typeName(): String \ {Cursor, Fail} =
        def words(acc) = match Cursor.peek() {
            case Token.Word(w) if not isColumnConstraintStart(w) and String.toUpperCase(w) != "AS" => { Cursor.advance(); words(w :: acc) }
            case _ => List.reverse(acc)
        };
        let ws = words(Nil);
        if (List.isEmpty(ws)) failHere("expected a type name, found ${Token.describe(Cursor.peek())}")
        else {
            let base = String.intercalate(" ", ws);
            if (acceptSym("(")) {
                def nums(acc) = {
                    let sign = if (acceptSym("-")) "-" else { let _ = acceptSym("+"); "" };
                    let v = match Cursor.peek() {
                        case Token.IntLit(i)  => { Cursor.advance(); "${i}" }
                        case Token.RealLit(r) => { Cursor.advance(); "${r}" }
                        case t => failHere("expected a number in type name, found ${Token.describe(t)}")
                    };
                    if (acceptSym(",")) nums((sign + v) :: acc) else List.reverse((sign + v) :: acc)
                };
                let ns = nums(Nil);
                expectSym(")");
                "${base}(${String.intercalate(",", ns)})"
            } else base
        }

    def isColumnConstraintStart(w: String): Bool =
        List.memberOf(String.toUpperCase(w),
            "CONSTRAINT" :: "PRIMARY" :: "NOT" :: "NULL" :: "UNIQUE" :: "CHECK" :: "DEFAULT" ::
            "COLLATE" :: "REFERENCES" :: "GENERATED" :: Nil)

    // ---- CREATE --------------------------------------------------------

    def create(): Stmt \ {Cursor, Fail} =
        expect("CREATE");
        let _ = accept("TEMP") or accept("TEMPORARY");
        let unique = accept("UNIQUE");
        if (accept("TABLE")) {
            if (unique) failHere("UNIQUE is not valid before TABLE") else Stmt.CreateTable(createTable())
        }
        else if (accept("INDEX")) Stmt.CreateIndex(createIndex(unique))
        else if (accept("VIEW")) {
            if (unique) failHere("UNIQUE is not valid before VIEW") else Stmt.CreateView(createView())
        }
        else failHere("only CREATE TABLE, CREATE INDEX and CREATE VIEW are supported")

    def createView(): CreateView \ {Cursor, Fail} =
        ifNotExists();
        let name = qualifiedName();
        let columns = if (acceptSym("(")) { let cs = commaList(identifier); expectSym(")"); cs } else Nil;
        expect("AS");
        let q = selectStmt();
        { name = name, columns = columns, body = q }

    def ifNotExists(): Unit \ {Cursor, Fail} =
        if (accept("IF")) { expect("NOT"); expect("EXISTS") } else ()

    def createTable(): CreateTable \ {Cursor, Fail} = region rc {
        ifNotExists();
        let name = qualifiedName();
        if (peekIs("AS")) failHere("CREATE TABLE ... AS SELECT is not supported")
        else {
            expectSym("(");
            let columns = MutList.empty(rc);
            let tablePk = Ref.fresh(rc, Nil);
            def items() = {
                if (peekIs("CONSTRAINT") or peekIs("PRIMARY") or peekIs("UNIQUE") or peekIs("CHECK") or peekIs("FOREIGN")) {
                    match tableConstraint() {
                        case Some(pk) => Ref.put(pk, tablePk)
                        case None     => ()
                    }
                } else MutList.push(columnDef(), columns);
                if (acceptSym(",")) items() else expectSym(")")
            };
            items();
            def options(wr) = {
                if (accept("WITHOUT")) { expect("ROWID"); let _ = acceptSym(","); options(true) }
                else if (accept("STRICT")) { let _ = acceptSym(","); options(wr) }
                else wr
            };
            let withoutRowid = options(false);
            { name = name, columns = MutList.toList(columns), tablePrimaryKey = Ref.get(tablePk), withoutRowid = withoutRowid }
        }
    }

    ///
    /// `name` or `schema.name`; the schema part is dropped.
    ///
    def qualifiedName(): String \ {Cursor, Fail} =
        let first = identifier();
        if (acceptSym(".")) identifier() else first

    def columnDef(): ColumnDef \ {Cursor, Fail} =
        let name = identifier();
        let declaredType = match Cursor.peek() {
            case Token.Word(w) if not isColumnConstraintStart(w) => Some(typeName())
            case _ => None
        };
        def constraints(pk, pkDesc, nn, co) = {
            if (accept("CONSTRAINT")) { let _ = anyName(); constraints(pk, pkDesc, nn, co) }
            else if (accept("PRIMARY")) {
                expect("KEY");
                let desc = if (accept("DESC")) true else { let _ = accept("ASC"); false };
                conflictClause();
                let _ = accept("AUTOINCREMENT");
                constraints(true, desc, nn, co)
            }
            else if (accept("NOT")) { expect("NULL"); conflictClause(); constraints(pk, pkDesc, true, co) }
            else if (accept("NULL")) { conflictClause(); constraints(pk, pkDesc, nn, co) }
            else if (accept("UNIQUE")) { conflictClause(); constraints(pk, pkDesc, nn, co) }
            else if (accept("CHECK")) { expectSym("("); let _ = expr(); expectSym(")"); constraints(pk, pkDesc, nn, co) }
            else if (accept("DEFAULT")) { defaultValue(); constraints(pk, pkDesc, nn, co) }
            else if (accept("COLLATE")) { let c = anyName(); constraints(pk, pkDesc, nn, Some(c)) }
            else if (accept("REFERENCES")) { foreignKeyClause(); constraints(pk, pkDesc, nn, co) }
            else if (peekIs("GENERATED") or peekIs("AS")) failHere("generated columns are not supported")
            else (pk, pkDesc, nn, co)
        };
        let (primaryKey, primaryKeyDesc, notNull, collation) = constraints(false, false, false, None);
        { name = name, declaredType = declaredType, primaryKey = primaryKey, primaryKeyDesc = primaryKeyDesc, notNull = notNull, collation = collation }

    def defaultValue(): Unit \ {Cursor, Fail} =
        if (acceptSym("(")) { let _ = expr(); expectSym(")") }
        else {
            let _ = acceptSym("-") or acceptSym("+");
            match Cursor.peek() {
                case Token.IntLit(_)  => Cursor.advance()
                case Token.RealLit(_) => Cursor.advance()
                case Token.StrLit(_)  => Cursor.advance()
                case Token.BlobLit(_) => Cursor.advance()
                case Token.Word(_)    => Cursor.advance()
                case Token.Quoted(_)  => Cursor.advance()
                case t => failHere("expected a default value, found ${Token.describe(t)}")
            }
        }

    def conflictClause(): Unit \ {Cursor, Fail} =
        if (accept("ON")) { expect("CONFLICT"); let _ = anyName(); () } else ()

    ///
    /// `REFERENCES table [(cols)] {ON DELETE|UPDATE action | MATCH name} [[NOT] DEFERRABLE [INITIALLY ...]]`
    ///
    def foreignKeyClause(): Unit \ {Cursor, Fail} =
        let _ = identifier();
        if (acceptSym("(")) { let _ = commaList(identifier); expectSym(")") } else ();
        def actions() = {
            if (accept("ON")) {
                if (accept("DELETE") or accept("UPDATE")) {
                    if (accept("SET")) { if (accept("NULL") or accept("DEFAULT")) () else failHere("expected NULL or DEFAULT after SET") }
                    else if (accept("CASCADE") or accept("RESTRICT")) ()
                    else if (accept("NO")) expect("ACTION")
                    else failHere("expected a foreign key action");
                    actions()
                } else failHere("expected DELETE or UPDATE after ON")
            }
            else if (accept("MATCH")) { let _ = anyName(); actions() }
            else ()
        };
        actions();
        let _ = accept("NOT");
        if (accept("DEFERRABLE")) {
            if (accept("INITIALLY")) { if (accept("DEFERRED") or accept("IMMEDIATE")) () else failHere("expected DEFERRED or IMMEDIATE") } else ()
        } else ()

    ///
    /// A table constraint; returns the column names of a PRIMARY KEY.
    ///
    def tableConstraint(): Option[List[String]] \ {Cursor, Fail} =
        if (accept("CONSTRAINT")) { let _ = anyName(); () } else ();
        if (accept("PRIMARY")) {
            expect("KEY");
            expectSym("(");
            let cols = commaList(indexedColumnName);
            expectSym(")");
            conflictClause();
            Some(cols)
        }
        else if (accept("UNIQUE")) {
            expectSym("(");
            let _ = commaList(indexedColumnName);
            expectSym(")");
            conflictClause();
            None
        }
        else if (accept("CHECK")) { expectSym("("); let _ = expr(); expectSym(")"); None }
        else if (accept("FOREIGN")) {
            expect("KEY");
            expectSym("(");
            let _ = commaList(identifier);
            expectSym(")");
            expect("REFERENCES");
            foreignKeyClause();
            None
        }
        else failHere("expected a table constraint, found ${Token.describe(Cursor.peek())}")

    ///
    /// `name [COLLATE c] [ASC|DESC]` inside a PRIMARY KEY or UNIQUE constraint.
    ///
    def indexedColumnName(): String \ {Cursor, Fail} =
        let name = identifier();
        if (accept("COLLATE")) { let _ = anyName(); () } else ();
        let _ = accept("ASC") or accept("DESC");
        name

    def createIndex(unique: Bool): CreateIndex \ {Cursor, Fail} =
        ifNotExists();
        let name = qualifiedName();
        expect("ON");
        let table = identifier();
        expectSym("(");
        let columns = commaList(() -> {
            let e = expr();
            let collation = if (accept("COLLATE")) Some(anyName()) else None;
            let asc = if (accept("DESC")) false else { let _ = accept("ASC"); true };
            (e, asc, collation)
        });
        expectSym(")");
        let partial = if (accept("WHERE")) Some(expr()) else None;
        { name = name, table = table, unique = unique, columns = columns, partial = partial }

}
