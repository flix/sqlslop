// Common table expressions on the `joins` fixture:
// a(id, name) = (1,'one') (2,'two') (3,'three')
// b(id, a_id, v) = (10,1,1.5) (11,1,2.5) (12,2,NULL) (13,99,4.0)
use SqlSlop.Exec
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.Plan
use SqlSlop.Schema
use SqlSlop.SqlError.SqlError
use SqlSlop.Sql.Parser
use SqlSlop.Value.Value

def wq(sql: String): Result[SqlError, (Vector[String], List[Vector[Value]])] =
    run {
        Exec.runSql(sql)
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult

def wrows(sql: String): Result[SqlError, List[Vector[Value]]] = Result.map(snd, wq(sql))

def wi(x: Int64): Value = Value.Integer(x)
def wt(x: String): Value = Value.Text(x)

@Test
def cteOrdinary(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{wt("one"), wi(2i64)} :: Vector#{wt("two"), wi(1i64)} :: Nil),
        wrows("WITH counts AS (SELECT a_id, COUNT(*) AS n FROM b GROUP BY a_id) SELECT a.name, counts.n FROM counts JOIN a ON a.id = counts.a_id ORDER BY a.id"));
    // renamed columns, a CTE referencing an earlier one, a CTE used twice
    match wq("WITH x(p, q) AS (SELECT id, name FROM a), y AS (SELECT p FROM x WHERE q <> 'two') SELECT * FROM y ORDER BY p") {
        case Ok((cols, rows)) =>
            Assert.assertEq(expected = Vector#{"p"}, cols);
            Assert.assertEq(expected = Vector#{wi(1i64)} :: Vector#{wi(3i64)} :: Nil, rows)
        case Err(e) => Assert.fail(SqlError.message(e))
    };
    Assert.assertEq(expected = Ok(Vector#{wi(3i64), wi(3i64)} :: Nil), wrows("WITH t AS (SELECT id FROM a) SELECT (SELECT COUNT(*) FROM t), (SELECT MAX(id) FROM t)"));
    // a CTE shadows a table of the same name, and is visible inside subqueries
    Assert.assertEq(expected = Ok(Vector#{wi(1i64)} :: Nil), wrows("WITH a AS (SELECT 1 AS id) SELECT id FROM a"));
    Assert.assertEq(expected = Ok(Vector#{wi(1i64)} :: Vector#{wi(2i64)} :: Nil), wrows("WITH keep AS (SELECT 1 AS id UNION ALL SELECT 2) SELECT id FROM a WHERE id IN (SELECT id FROM keep) ORDER BY id"))

@Test
def cteRecursive(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{wi(55i64), wi(10i64)} :: Nil), wrows("WITH RECURSIVE n(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM n WHERE x < 10) SELECT SUM(x), COUNT(*) FROM n"));
    // UNION deduplicates and so terminates a cycle; LIMIT stops UNION ALL
    Assert.assertEq(expected = Ok(Vector#{wi(1i64)} :: Vector#{wi(2i64)} :: Vector#{wi(3i64)} :: Nil), wrows("WITH RECURSIVE n(x) AS (SELECT 1 UNION SELECT (x % 3) + 1 FROM n) SELECT x FROM n ORDER BY x"));
    Assert.assertEq(expected = Ok(Vector#{wi(1i64)} :: Vector#{wi(2i64)} :: Vector#{wi(3i64)} :: Nil), wrows("WITH RECURSIVE n(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM n LIMIT 3) SELECT x FROM n"));
    // queue order: rows come out in the order they were produced
    Assert.assertEq(expected = Ok(Vector#{wi(1i64)} :: Vector#{wi(2i64)} :: Vector#{wi(4i64)} :: Vector#{wi(8i64)} :: Nil),
        wrows("WITH RECURSIVE t(x) AS (SELECT 1 UNION ALL SELECT x * 2 FROM t WHERE x < 8) SELECT x FROM t"));
    // the step may join base tables and use the previous row's values
    Assert.assertEq(expected = Ok(Vector#{wi(1i64), wi(0i64)} :: Vector#{wi(10i64), wi(1i64)} :: Vector#{wi(11i64), wi(1i64)} :: Nil),
        wrows("WITH RECURSIVE walk(id, depth) AS (SELECT 1, 0 UNION ALL SELECT b.id, w.depth + 1 FROM b JOIN walk w ON b.a_id = w.id) SELECT id, depth FROM walk ORDER BY depth, id"));
    // the RECURSIVE keyword is optional, and a recursive CTE can feed a later one
    Assert.assertEq(expected = Ok(Vector#{wi(40i64)} :: Nil), wrows("WITH c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c WHERE x < 4), d AS (SELECT x * 10 AS y FROM c) SELECT MAX(y) FROM d"))

@Test
def cteErrorsAndGuard(): Unit \ Assert =
    let err = sql -> match wq(sql) { case Err(e) => SqlError.message(e) case Ok(_) => "ok" };
    Assert.assertEq(expected = "runtime error: circular reference: t", err("WITH t AS (SELECT * FROM t) SELECT * FROM t"));
    Assert.assertEq(expected = "runtime error: table t has 1 values for 2 columns", err("WITH t(a, b) AS (SELECT 1) SELECT * FROM t"));
    Assert.assertEq(expected = "runtime error: SELECTs to the left and right of UNION ALL do not have the same number of result columns", err("WITH RECURSIVE n(x) AS (SELECT 1 UNION ALL SELECT x, x FROM n) SELECT * FROM n"));
    Assert.assertEq(expected = "runtime error: recursive common table expression must use UNION or UNION ALL, not EXCEPT", err("WITH RECURSIVE n(x) AS (SELECT 1 EXCEPT SELECT x FROM n) SELECT * FROM n"));
    // a recursion without a stop condition errors instead of hanging
    Assert.assertTrue(String.startsWith(prefix = "runtime error: recursive query produced more than", err("WITH RECURSIVE n(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM n) SELECT COUNT(*) FROM n")))

@Test
def cteExplain(): Unit \ Assert =
    let plan = run {
        Plan.explain(Plan.plan(Parser.parseSelect("WITH RECURSIVE n(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM n WHERE x < 3) SELECT x FROM n"), Schema.load()))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult;
    match plan {
        case Ok(text) =>
            Assert.assertTrue(String.contains(substr = "SCAN RECURSIVE CTE", text));
            Assert.assertTrue(String.contains(substr = "SCAN CTE ROW", text))
        case Err(e) => Assert.fail(SqlError.message(e))
    }
