use SqlSlop.Exec
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.SqlError.SqlError
use SqlSlop.Value.Value

def tiny(sql: String): Result[SqlError, (Vector[String], List[Vector[Value]])] =
    run {
        Exec.runSql(sql)
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult

def rowsOf(sql: String): Result[SqlError, List[Vector[Value]]] = Result.map(snd, tiny(sql))

def ex_i(x: Int64): Value = Value.Integer(x)
def ex_t(x: String): Value = Value.Text(x)

@Test
def execSelectStar(): Unit \ Assert = match tiny("SELECT * FROM t") {
    case Err(e) => Assert.fail(SqlError.message(e))
    case Ok((cols, rows)) =>
        Assert.assertEq(expected = Vector#{"id", "name", "score", "data", "flag"}, cols);
        Assert.assertEq(expected = 5, List.length(rows));
        // the rowid alias column carries the rowid, in rowid order
        Assert.assertEq(expected = ex_i(-7i64) :: ex_i(1i64) :: ex_i(2i64) :: ex_i(3i64) :: ex_i(1000000i64) :: Nil, List.map(r -> Vector.get(0, r), rows))
}

@Test
def execProjectionAndAliases(): Unit \ Assert = match tiny("SELECT name AS n, score * 2 AS doubled, id + 1, rowid, flag FROM t WHERE id = 1") {
    case Err(e) => Assert.fail(SqlError.message(e))
    case Ok((cols, rows)) =>
        Assert.assertEq(expected = Vector#{"n", "doubled", "(id + 1)", "id", "flag"}, cols);
        Assert.assertEq(expected = Vector#{ex_t("alpha"), Value.Real(1.98f64), ex_i(2i64), ex_i(1i64), ex_i(0i64)} :: Nil, rows)
}

@Test
def execWhereThreeValued(): Unit \ Assert =
    // NULL flags are neither = 1 nor != 1
    Assert.assertEq(expected = Ok(ex_i(2i64) :: Nil), Result.map(List.map(r -> Vector.get(0, r)), rowsOf("SELECT id FROM t WHERE flag = 1")));
    Assert.assertEq(expected = Ok(ex_i(-7i64) :: ex_i(1i64) :: ex_i(1000000i64) :: Nil), Result.map(List.map(r -> Vector.get(0, r)), rowsOf("SELECT id FROM t WHERE flag != 1")));
    Assert.assertEq(expected = Ok(ex_i(3i64) :: Nil), Result.map(List.map(r -> Vector.get(0, r)), rowsOf("SELECT id FROM t WHERE flag IS NULL")));
    Assert.assertEq(expected = Ok(ex_i(-7i64) :: ex_i(1i64) :: ex_i(2i64) :: ex_i(1000000i64) :: Nil), Result.map(List.map(r -> Vector.get(0, r)), rowsOf("SELECT id FROM t WHERE name IS NOT NULL")))

@Test
def execOrderByAndLimit(): Unit \ Assert =
    let ids = sql -> Result.map(List.map(r -> Vector.get(0, r)), rowsOf(sql));
    Assert.assertEq(expected = Ok(ex_i(-7i64) :: ex_i(1i64) :: ex_i(2i64) :: Nil), ids("SELECT id FROM t ORDER BY id LIMIT 3"));
    Assert.assertEq(expected = Ok(ex_i(2i64) :: ex_i(3i64) :: Nil), ids("SELECT id FROM t ORDER BY id LIMIT 2 OFFSET 2"));
    Assert.assertEq(expected = Ok(ex_i(2i64) :: ex_i(3i64) :: Nil), ids("SELECT id FROM t ORDER BY id LIMIT 2, 2"));
    // NULL sorts first ascending; reals and integers mix numerically
    // scores: NULL, -1.5, 5e-324, 0.99, 1e300
    Assert.assertEq(expected = Ok(ex_i(3i64) :: ex_i(2i64) :: ex_i(1000000i64) :: ex_i(1i64) :: ex_i(-7i64) :: Nil), ids("SELECT id FROM t ORDER BY score"));
    Assert.assertEq(expected = Ok(ex_i(-7i64) :: ex_i(1i64) :: ex_i(1000000i64) :: ex_i(2i64) :: ex_i(3i64) :: Nil), ids("SELECT id FROM t ORDER BY score DESC"));
    // by result column number and by alias
    // names: NULL, '', 'Antônio Carlos Jobim', 'alpha', 'negative rowid' (binary order: 'A' < 'a')
    Assert.assertEq(expected = Ok(ex_i(3i64) :: ex_i(1000000i64) :: ex_i(2i64) :: ex_i(1i64) :: ex_i(-7i64) :: Nil), ids("SELECT id, name AS n FROM t ORDER BY 2, id"));
    Assert.assertEq(expected = Ok(ex_i(-7i64) :: ex_i(1i64) :: ex_i(2i64) :: ex_i(1000000i64) :: ex_i(3i64) :: Nil), ids("SELECT id, name AS n FROM t ORDER BY n DESC, id"));
    Assert.assertTrue(Result.isErr(ids("SELECT id FROM t ORDER BY 3")))

@Test
def execRowidLookupReadsOnePath(): Unit \ Assert =
    let result = run {
        Pager.withCounting(() -> Exec.runSql("SELECT name FROM t WHERE rowid = -7"))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    match result {
        case Err(e) => Assert.fail(SqlError.message(e))
        case Ok(((_, rows), reads)) =>
            Assert.assertEq(expected = Vector#{ex_t("negative rowid")} :: Nil, rows);
            // schema page + one leaf
            Assert.assertEq(expected = 2, reads)
    };
    Assert.assertEq(expected = Ok(Nil), rowsOf("SELECT name FROM t WHERE id = 4 AND flag = 1"));
    Assert.assertEq(expected = Ok(Vector#{ex_t("alpha")} :: Nil), rowsOf("SELECT name FROM t WHERE 1 = id AND flag = 0"));
    Assert.assertEq(expected = Ok(Nil), rowsOf("SELECT name FROM t WHERE id = 1 AND flag = 1"))

@Test
def execNoFrom(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{ex_i(2i64), ex_t("ab"), Value.Null} :: Nil), rowsOf("SELECT 1 + 1, 'a' || 'b', NULL"));
    match tiny("SELECT 1 AS one") {
        case Ok((cols, _)) => Assert.assertEq(expected = Vector#{"one"}, cols)
        case Err(e)        => Assert.fail(SqlError.message(e))
    }

@Test
def execExpressions(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{ex_t("one"), ex_t("other"), ex_t("zero"), Value.Null, ex_t("zero")} :: Nil),
        rowsOf("SELECT CASE WHEN id < 0 THEN 'neg' WHEN id = 1 THEN 'one' ELSE 'other' END, CASE flag WHEN 1 THEN 'one' ELSE 'other' END, CASE flag WHEN 0 THEN 'zero' END, CASE WHEN flag IS NULL THEN 'null' END, CASE WHEN flag = 0 THEN 'zero' ELSE 'nonzero' END FROM t WHERE id = 1"));
    Assert.assertEq(expected = Ok(Vector#{ex_i(1i64), ex_i(0i64), Value.Null, ex_i(1i64)} :: Nil),
        rowsOf("SELECT 2 BETWEEN 1 AND 3, 2 NOT BETWEEN 1 AND 3, NULL BETWEEN 1 AND 3, 'b' BETWEEN 'a' AND 'c'"));
    Assert.assertEq(expected = Ok(Vector#{ex_i(1i64), ex_i(0i64), Value.Null, ex_i(0i64), ex_i(1i64)} :: Nil),
        rowsOf("SELECT 2 IN (1, 2), 2 NOT IN (1, 2), 3 IN (1, NULL), 3 IN (), 3 NOT IN ()"));
    Assert.assertEq(expected = Ok(Vector#{ex_t("ALPHA"), ex_i(5i64), ex_t("integer"), ex_t("real")} :: Nil),
        rowsOf("SELECT upper(name), length(name), typeof(id), typeof(score) FROM t WHERE id = 3 OR id = 1 ORDER BY id LIMIT 1"))

@Test
def execAffinityInComparisons(): Unit \ Assert =
    // INTEGER column compared with a text literal: the literal becomes numeric
    Assert.assertEq(expected = Ok(Vector#{ex_t("alpha")} :: Nil), rowsOf("SELECT name FROM t WHERE flag = '0'"));
    // TEXT column compared with a number: the number becomes text
    Assert.assertEq(expected = Ok(Nil), rowsOf("SELECT name FROM t WHERE name = 0"));
    // no affinity on either side: no conversion, so text and integer differ
    Assert.assertEq(expected = Ok(Vector#{ex_i(0i64)} :: Nil), rowsOf("SELECT '1' = 1"));
    Assert.assertEq(expected = Ok(Vector#{ex_i(1i64)} :: Nil), rowsOf("SELECT CAST('1' AS INTEGER) = 1"))

@Test
def execBlobsAndUnicode(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{Value.Blob(Vector#{0i8, 1i8, 2i8}), ex_t("000102"), ex_i(3i64)} :: Nil),
        rowsOf("SELECT data, lower(hex(data)), length(data) FROM t WHERE id = 1"));
    Assert.assertEq(expected = Ok(Vector#{ex_t("Antônio Carlos Jobim"), ex_i(20i64), ex_t("ANTôNIO CARLOS JOBIM")} :: Nil),
        rowsOf("SELECT name, length(name), upper(name) FROM t WHERE name LIKE '%jobim'"))

@Test
def execErrors(): Unit \ Assert =
    let err = sql -> match tiny(sql) {
        case Err(e) => SqlError.message(e)
        case Ok(_)  => "ok"
    };
    Assert.assertEq(expected = "runtime error: no such table: nope", err("SELECT * FROM nope"));
    Assert.assertEq(expected = "runtime error: no such column: nope", err("SELECT nope FROM t"));
    Assert.assertEq(expected = "runtime error: no such column: x.id", err("SELECT x.id FROM t"));
    Assert.assertEq(expected = "runtime error: no such function: nosuch/1", err("SELECT nosuch(1) FROM t"));
    Assert.assertTrue(String.startsWith(prefix = "unsupported: aggregate", err("SELECT count(*) FROM t")));
    Assert.assertTrue(String.startsWith(prefix = "unsupported: JOIN", err("SELECT * FROM t JOIN t")));
    Assert.assertTrue(String.startsWith(prefix = "parse error at 13", err("SELECT * FROM")));
    Assert.assertTrue(String.startsWith(prefix = "runtime error: no such column: id", err("SELECT id")))

@Test
def execTableFormatting(): Unit \ Assert =
    let text = SqlSlop.Cli.formatTable(Vector#{"id", "name"}, Vector#{ex_i(1i64), ex_t("alpha")} :: Vector#{ex_i(-7i64), Value.Null} :: Nil);
    Assert.assertEq(expected = "id  name\n--  -----\n1   alpha\n-7\n", text)
