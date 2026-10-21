// Derived tables, views, USING and NATURAL joins on the `joins` fixture:
// a(id, name) = (1,'one') (2,'two') (3,'three')
// b(id, a_id, v) = (10,1,1.5) (11,1,2.5) (12,2,NULL) (13,99,4.0)
// views: ab = a JOIN b ON b.a_id = a.id (name, v); ab2(n, val) = ab WHERE v > 2
use SqlSlop.Exec
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.Plan
use SqlSlop.Schema
use SqlSlop.SqlError.SqlError
use SqlSlop.Sql.Parser
use SqlSlop.Value.Value

def dq(sql: String): Result[SqlError, (Vector[String], List[Vector[Value]])] =
    run {
        Exec.runSql(sql)
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult

def drows(sql: String): Result[SqlError, List[Vector[Value]]] = Result.map(snd, dq(sql))

def di(x: Int64): Value = Value.Integer(x)
def dt(x: String): Value = Value.Text(x)
def dr(x: Float64): Value = Value.Real(x)

@Test
def derivedViews(): Unit \ Assert =
    match dq("SELECT * FROM ab ORDER BY v") {
        case Ok((cols, rows)) =>
            Assert.assertEq(expected = Vector#{"name", "v"}, cols);
            Assert.assertEq(expected = Vector#{dt("two"), Value.Null} :: Vector#{dt("one"), dr(1.5f64)} :: Vector#{dt("one"), dr(2.5f64)} :: Nil, rows)
        case Err(e) => Assert.fail(SqlError.message(e))
    };
    // renamed columns, a view over a view, and a view alias
    Assert.assertEq(expected = Ok(Vector#{dt("one"), dr(2.5f64)} :: Nil), drows("SELECT n, val FROM ab2"));
    Assert.assertEq(expected = Ok(Vector#{dr(2.5f64)} :: Nil), drows("SELECT x.val FROM ab2 AS x WHERE x.n = 'one'"));
    Assert.assertEq(expected = Ok(Vector#{di(3i64)} :: Nil), drows("SELECT COUNT(*) FROM ab"));
    // .tables lists views too
    let result = run {
        Schema.tablesAndViews(Schema.load()) |> List.map(e -> e#name) |> List.sort
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult;
    Assert.assertEq(expected = Ok("a" :: "ab" :: "ab2" :: "b" :: "c" :: "w" :: Nil), result)

@Test
def derivedTables(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{di(1i64), di(2i64)} :: Nil),
        drows("SELECT * FROM (SELECT a_id, COUNT(*) AS n FROM b GROUP BY a_id) WHERE n > 1"));
    Assert.assertEq(expected = Ok(Vector#{di(2i64), dt("one")} :: Vector#{di(1i64), dt("two")} :: Nil),
        drows("SELECT d.n, a.name FROM (SELECT a_id, COUNT(*) AS n FROM b GROUP BY a_id) d JOIN a ON a.id = d.a_id ORDER BY a.id"));
    Assert.assertEq(expected = Ok(Vector#{di(2i64)} :: Nil),
        drows("SELECT COUNT(*) FROM (SELECT * FROM (SELECT * FROM b WHERE a_id = 1))"));
    // a derived column keeps its source column's affinity; a computed one has none
    Assert.assertEq(expected = Ok(Vector#{di(2i64)} :: Nil), drows("SELECT x FROM (SELECT a_id AS x FROM b) WHERE x = '2'"));
    Assert.assertEq(expected = Ok(Nil), drows("SELECT y FROM (SELECT a_id + 0 AS y FROM b) WHERE y = '2'"));
    match dq("SELECT * FROM (SELECT id + 1, name AS nm FROM a) LIMIT 1") {
        case Ok((cols, _)) => Assert.assertEq(expected = Vector#{"id + 1", "nm"}, cols)
        case Err(e)        => Assert.fail(SqlError.message(e))
    };
    // ORDER BY and LIMIT inside the subquery are honoured
    Assert.assertEq(expected = Ok(Vector#{di(13i64)} :: Nil), drows("SELECT id FROM (SELECT id FROM b ORDER BY id DESC LIMIT 1)"))

@Test
def derivedUsingAndNatural(): Unit \ Assert =
    // a and b share the column `id` (1..3 vs 10..13), so these join on it and match nothing
    Assert.assertEq(expected = Ok(Vector#{di(0i64)} :: Nil), drows("SELECT COUNT(*) FROM a JOIN b USING (id)"));
    Assert.assertEq(expected = Ok(Vector#{di(0i64)} :: Nil), drows("SELECT COUNT(*) FROM a NATURAL JOIN b"));
    match dq("SELECT * FROM a JOIN b USING (id)") {
        case Ok((cols, _)) => Assert.assertEq(expected = Vector#{"id", "name", "a_id", "v"}, cols)
        case Err(e)        => Assert.fail(SqlError.message(e))
    };
    // the shared column is not ambiguous when unqualified, and still reachable qualified
    Assert.assertEq(expected = Ok(Nil), drows("SELECT id, b.id FROM a JOIN b USING (id)"));
    // LEFT JOIN ... USING keeps every left row
    Assert.assertEq(expected = Ok(Vector#{di(1i64), Value.Null} :: Vector#{di(2i64), Value.Null} :: Vector#{di(3i64), Value.Null} :: Nil),
        drows("SELECT id, v FROM a LEFT JOIN b USING (id) ORDER BY id"));
    // a derived table on the right of USING
    Assert.assertEq(expected = Ok(Vector#{dt("one"), di(2i64)} :: Vector#{dt("two"), di(1i64)} :: Nil),
        drows("SELECT name, n FROM (SELECT id, name FROM a) JOIN (SELECT a_id AS id, COUNT(*) AS n FROM b GROUP BY a_id) USING (id) ORDER BY id"))

@Test
def derivedErrorsAndExplain(): Unit \ Assert =
    let err = sql -> match dq(sql) { case Err(e) => SqlError.message(e) case Ok(_) => "ok" };
    Assert.assertEq(expected = "runtime error: no such column: rowid", err("SELECT rowid FROM (SELECT 1 AS a)"));
    Assert.assertEq(expected = "runtime error: no such column: d.a", err("SELECT d.a FROM (SELECT 1 AS a)"));
    Assert.assertEq(expected = "runtime error: no such table: nope", err("SELECT * FROM nope"));
    Assert.assertEq(expected = "runtime error: cannot join using column v - column not present in both tables", err("SELECT * FROM a JOIN b USING (v)"));
    let plan = run {
        Plan.explain(Plan.plan(Parser.parseSelect("SELECT * FROM a JOIN (SELECT a_id FROM b WHERE v > 1) d ON d.a_id = a.id"), Schema.load()))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult;
    Assert.assertEq(expected = Ok("    SCAN a\n        SCAN b\n      FILTER\n    PROJECT 1 columns\n  INNER JOIN SCAN SUBQUERY\nPROJECT 3 columns\n"), plan)
