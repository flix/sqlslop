// Joins, aggregates, GROUP BY / HAVING and DISTINCT on the `joins` fixture:
// a(id, name) = (1,'one') (2,'two') (3,'three')
// b(id, a_id, v) = (10,1,1.5) (11,1,2.5) (12,2,NULL) (13,99,4.0)
use SqlSlop.Exec
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.SqlError.SqlError
use SqlSlop.Value.Value

def jq(sql: String): Result[SqlError, (Vector[String], List[Vector[Value]])] =
    run {
        Exec.runSql(sql)
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult

def jrows(sql: String): Result[SqlError, List[Vector[Value]]] = Result.map(snd, jq(sql))

def ji(x: Int64): Value = Value.Integer(x)
def jt(x: String): Value = Value.Text(x)
def jr(x: Float64): Value = Value.Real(x)

@Test
def joinInner(): Unit \ Assert =
    Assert.assertEq(expected = Ok(
        Vector#{jt("one"), ji(10i64)} :: Vector#{jt("one"), ji(11i64)} :: Vector#{jt("two"), ji(12i64)} :: Nil),
        jrows("SELECT a.name, b.id FROM a JOIN b ON b.a_id = a.id ORDER BY b.id"));
    // same with the table order swapped and the condition in WHERE
    Assert.assertEq(expected = Ok(
        Vector#{jt("one"), ji(10i64)} :: Vector#{jt("one"), ji(11i64)} :: Vector#{jt("two"), ji(12i64)} :: Nil),
        jrows("SELECT a.name, b.id FROM b, a WHERE a.id = b.a_id ORDER BY b.id"))

@Test
def joinLeft(): Unit \ Assert =
    Assert.assertEq(expected = Ok(
        Vector#{ji(1i64), ji(10i64)} :: Vector#{ji(1i64), ji(11i64)} :: Vector#{ji(2i64), ji(12i64)} :: Vector#{ji(3i64), Value.Null} :: Nil),
        jrows("SELECT a.id, b.id FROM a LEFT JOIN b ON b.a_id = a.id ORDER BY a.id, b.id"));
    // dangling b row survives when b is on the left
    Assert.assertEq(expected = Ok(Vector#{ji(13i64), Value.Null} :: Nil),
        jrows("SELECT b.id, a.name FROM b LEFT JOIN a ON a.id = b.a_id WHERE a.id IS NULL"));
    // a WHERE on the right side of a LEFT JOIN filters after null extension
    Assert.assertEq(expected = Ok(Vector#{ji(3i64)} :: Nil),
        jrows("SELECT a.id FROM a LEFT JOIN b ON b.a_id = a.id WHERE b.id IS NULL"));
    // the ON clause may add a condition that does not remove left rows
    Assert.assertEq(expected = Ok(Vector#{ji(1i64), ji(11i64)} :: Vector#{ji(2i64), Value.Null} :: Vector#{ji(3i64), Value.Null} :: Nil),
        jrows("SELECT a.id, b.id FROM a LEFT JOIN b ON b.a_id = a.id AND b.v > 2 ORDER BY a.id"))

@Test
def joinCrossAndSelf(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{ji(12i64)} :: Nil), jrows("SELECT COUNT(*) FROM a CROSS JOIN b"));
    Assert.assertEq(expected = Ok(Vector#{ji(12i64)} :: Nil), jrows("SELECT COUNT(*) FROM a, b"));
    Assert.assertEq(expected = Ok(Vector#{jt("one"), jt("two")} :: Vector#{jt("two"), jt("three")} :: Nil),
        jrows("SELECT x.name, y.name FROM a x JOIN a y ON y.id = x.id + 1 ORDER BY x.id"));
    Assert.assertEq(expected = Ok(Vector#{ji(1i64), jt("one"), ji(10i64), ji(1i64), jr(1.5f64)} :: Nil),
        jrows("SELECT * FROM a JOIN b ON b.a_id = a.id WHERE b.id = 10"))

@Test
def joinColumnResolution(): Unit \ Assert =
    let err = sql -> match jq(sql) { case Err(e) => SqlError.message(e) case Ok(_) => "ok" };
    Assert.assertEq(expected = "runtime error: ambiguous column name: id", err("SELECT id FROM a JOIN b ON b.a_id = a.id"));
    Assert.assertEq(expected = "runtime error: no such column: c.id", err("SELECT c.id FROM a JOIN b ON b.a_id = a.id"));
    Assert.assertEq(expected = "runtime error: no such table: c", err("SELECT c.* FROM a"));
    // unqualified names that are unique resolve across tables
    Assert.assertEq(expected = Ok(Vector#{jt("one"), jr(1.5f64)} :: Nil), jrows("SELECT name, v FROM a JOIN b ON a_id = a.id WHERE b.id = 10"));
    match jq("SELECT a.*, b.v FROM a JOIN b ON b.a_id = a.id WHERE b.id = 10") {
        case Ok((cols, _)) => Assert.assertEq(expected = Vector#{"id", "name", "v"}, cols)
        case Err(e)        => Assert.fail(SqlError.message(e))
    }

@Test
def aggregatesWholeTable(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{ji(4i64), ji(3i64), jr(8.0f64), jr(8.0f64), jr(2.6666666666666665f64), jr(1.5f64), jr(4.0f64), jt("1.5,2.5,4.0")} :: Nil),
        jrows("SELECT COUNT(*), COUNT(v), SUM(v), TOTAL(v), AVG(v), MIN(v), MAX(v), GROUP_CONCAT(v) FROM b"));
    Assert.assertEq(expected = Ok(Vector#{ji(103i64), jt("integer"), ji(10i64), ji(13i64), jt("10;11;12;13")} :: Nil),
        jrows("SELECT SUM(a_id), typeof(SUM(a_id)), MIN(id), MAX(id), GROUP_CONCAT(id, ';') FROM b"));
    // empty input: one row of neutral values
    Assert.assertEq(expected = Ok(Vector#{ji(0i64), Value.Null, Value.Null, jr(0.0f64), Value.Null, Value.Null} :: Nil),
        jrows("SELECT COUNT(*), SUM(v), AVG(v), TOTAL(v), MIN(v), GROUP_CONCAT(v) FROM b WHERE 0"));
    Assert.assertEq(expected = Ok(Nil), jrows("SELECT COUNT(*) FROM b WHERE 0 GROUP BY a_id"))

@Test
def aggregatesGroupByHaving(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{ji(1i64), ji(2i64), jr(4.0f64)} :: Vector#{ji(2i64), ji(1i64), Value.Null} :: Vector#{ji(99i64), ji(1i64), jr(4.0f64)} :: Nil),
        jrows("SELECT a_id, COUNT(*), SUM(v) FROM b GROUP BY a_id"));
    Assert.assertEq(expected = Ok(Vector#{ji(1i64), ji(2i64)} :: Nil),
        jrows("SELECT a_id, COUNT(*) AS n FROM b GROUP BY a_id HAVING n > 1"));
    Assert.assertEq(expected = Ok(Vector#{ji(99i64)} :: Vector#{ji(1i64)} :: Nil),
        jrows("SELECT a_id FROM b GROUP BY a_id HAVING SUM(v) >= 4 ORDER BY a_id DESC"));
    // bare column from the first row of each group, or the extreme row with one min/max
    Assert.assertEq(expected = Ok(Vector#{ji(1i64), ji(10i64)} :: Vector#{ji(2i64), ji(12i64)} :: Vector#{ji(99i64), ji(13i64)} :: Nil),
        jrows("SELECT a_id, id FROM b GROUP BY a_id"));
    Assert.assertEq(expected = Ok(Vector#{ji(1i64), ji(11i64), jr(2.5f64)} :: Vector#{ji(2i64), ji(12i64), Value.Null} :: Vector#{ji(99i64), ji(13i64), jr(4.0f64)} :: Nil),
        jrows("SELECT a_id, id, MAX(v) FROM b GROUP BY a_id"));
    // grouping by a result alias / number and ordering by an aggregate
    Assert.assertEq(expected = Ok(Vector#{jt("one"), ji(2i64)} :: Vector#{jt("two"), ji(1i64)} :: Vector#{jt("three"), ji(0i64)} :: Nil),
        jrows("SELECT a.name AS n, COUNT(b.id) AS c FROM a LEFT JOIN b ON b.a_id = a.id GROUP BY 1 ORDER BY COUNT(b.id) DESC, a.id"));
    // keys compare numerically: 1 and 1.0 share a group, '1' does not
    Assert.assertEq(expected = Ok(Vector#{ji(1i64), ji(3i64)} :: Vector#{jt("1"), ji(1i64)} :: Nil),
        jrows("SELECT CASE id WHEN 10 THEN 1 WHEN 11 THEN 1.0 WHEN 12 THEN 1 ELSE '1' END AS k, COUNT(*) FROM b GROUP BY k"))

@Test
def aggregatesDistinctAndErrors(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{ji(3i64), ji(4i64), jt("1,2,99")} :: Nil),
        jrows("SELECT COUNT(DISTINCT a_id), COUNT(a_id), GROUP_CONCAT(DISTINCT a_id) FROM b"));
    Assert.assertEq(expected = Ok(Vector#{ji(1i64)} :: Vector#{ji(2i64)} :: Vector#{ji(99i64)} :: Nil), jrows("SELECT DISTINCT a_id FROM b ORDER BY a_id"));
    Assert.assertEq(expected = Ok(Vector#{ji(1i64)} :: Vector#{ji(2i64)} :: Nil), jrows("SELECT DISTINCT a_id FROM b ORDER BY a_id LIMIT 2"));
    Assert.assertEq(expected = Ok(Vector#{ji(1i64), jt("x")} :: Nil), jrows("SELECT DISTINCT 1, 'x' FROM b"));
    let err = sql -> match jq(sql) { case Err(e) => SqlError.message(e) case Ok(_) => "ok" };
    Assert.assertEq(expected = "runtime error: misuse of aggregate function COUNT()", err("SELECT 1 FROM b WHERE COUNT(*) > 1"));
    Assert.assertEq(expected = "runtime error: misuse of aggregate function MAX()", err("SELECT SUM(MAX(v)) FROM b"));
    Assert.assertEq(expected = "runtime error: wrong number of arguments to function count()", err("SELECT count(id, v) FROM b"))

@Test
def aggregateIntegerOverflow(): Unit \ Assert =
    let err = sql -> match jq(sql) { case Err(e) => SqlError.message(e) case Ok(_) => "ok" };
    Assert.assertEq(expected = "runtime error: integer overflow", err("SELECT SUM(9223372036854775807) FROM b"))

@Test
def resultColumnNamesKeepSourceText(): Unit \ Assert =
    match jq("SELECT COUNT(*), count(*), a.name, name, b.v * 2, SubStr( name , 1, 2) FROM a JOIN b ON b.a_id = a.id") {
        case Ok((cols, _)) => Assert.assertEq(expected = Vector#{"COUNT(*)", "count(*)", "name", "name", "b.v * 2", "SubStr( name , 1, 2)"}, cols)
        case Err(e)        => Assert.fail(SqlError.message(e))
    }
