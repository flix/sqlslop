// Set operations, VALUES and RIGHT / FULL joins on the `joins` fixture:
// a(id, name) = (1,'one') (2,'two') (3,'three')
// b(id, a_id, v) = (10,1,1.5) (11,1,2.5) (12,2,NULL) (13,99,4.0)
use SqlSlop.Exec
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.SqlError.SqlError
use SqlSlop.Value.Value

def cq(sql: String): Result[SqlError, (Vector[String], List[Vector[Value]])] =
    run {
        Exec.runSql(sql)
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult

def crows(sql: String): Result[SqlError, List[Vector[Value]]] = Result.map(snd, cq(sql))

def ci(x: Int64): Value = Value.Integer(x)
def ct(x: String): Value = Value.Text(x)
def cr(x: Float64): Value = Value.Real(x)

@Test
def compoundSetOperations(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{ci(1i64)} :: Vector#{ci(2i64)} :: Vector#{ci(3i64)} :: Vector#{ci(99i64)} :: Nil),
        crows("SELECT id FROM a UNION SELECT a_id FROM b ORDER BY 1"));
    Assert.assertEq(expected = Ok(Vector#{ci(1i64)} :: Vector#{ci(1i64)} :: Vector#{ci(2i64)} :: Vector#{ci(99i64)} :: Nil),
        crows("SELECT a_id FROM b UNION ALL SELECT id FROM a WHERE id > 5 ORDER BY a_id"));
    Assert.assertEq(expected = Ok(Vector#{ci(1i64)} :: Vector#{ci(2i64)} :: Nil), crows("SELECT id FROM a INTERSECT SELECT a_id FROM b ORDER BY id"));
    Assert.assertEq(expected = Ok(Vector#{ci(3i64)} :: Nil), crows("SELECT id FROM a EXCEPT SELECT a_id FROM b"));
    Assert.assertEq(expected = Ok(Vector#{ci(99i64)} :: Nil), crows("SELECT a_id FROM b EXCEPT SELECT id FROM a"));
    // left to right, distinct results, LIMIT on the whole
    Assert.assertEq(expected = Ok(Vector#{ci(2i64)} :: Nil), crows("SELECT 1 UNION ALL SELECT 2 UNION ALL SELECT 1 EXCEPT SELECT 1"));
    Assert.assertEq(expected = Ok(Vector#{ci(1i64)} :: Vector#{ci(2i64)} :: Nil), crows("SELECT 1 UNION ALL SELECT 2 UNION ALL SELECT 3 LIMIT 2"));
    // keys compare numerically and NULL is a value of its own
    Assert.assertEq(expected = Ok(Vector#{Value.Null} :: Vector#{cr(1.5f64)} :: Vector#{cr(2.5f64)} :: Vector#{cr(4.0f64)} :: Nil),
        crows("SELECT v FROM b UNION SELECT v FROM b ORDER BY v"));
    Assert.assertEq(expected = Ok(Vector#{ci(1i64)} :: Nil), crows("SELECT 1 UNION SELECT 1.0"));
    // columns and ORDER BY by alias of the first SELECT
    match cq("SELECT name AS n, id FROM a WHERE id = 1 UNION SELECT 'z', a_id FROM b WHERE id = 13 ORDER BY n DESC") {
        case Ok((cols, rows)) =>
            Assert.assertEq(expected = Vector#{"n", "id"}, cols);
            Assert.assertEq(expected = Vector#{ct("z"), ci(99i64)} :: Vector#{ct("one"), ci(1i64)} :: Nil, rows)
        case Err(e) => Assert.fail(SqlError.message(e))
    }

@Test
def compoundValues(): Unit \ Assert =
    match cq("VALUES (1, 'a'), (2, 'b')") {
        case Ok((cols, rows)) =>
            Assert.assertEq(expected = Vector#{"column1", "column2"}, cols);
            Assert.assertEq(expected = Vector#{ci(1i64), ct("a")} :: Vector#{ci(2i64), ct("b")} :: Nil, rows)
        case Err(e) => Assert.fail(SqlError.message(e))
    };
    Assert.assertEq(expected = Ok(Vector#{ct("b")} :: Nil), crows("SELECT column2 FROM (VALUES (1, 'a'), (2, 'b')) WHERE column1 = 2"));
    Assert.assertEq(expected = Ok(Vector#{ct("one"), ct("x")} :: Vector#{ct("two"), ct("y")} :: Nil),
        crows("SELECT a.name, v.column2 FROM a JOIN (VALUES (1, 'x'), (2, 'y')) v ON v.column1 = a.id ORDER BY a.id"))

@Test
def compoundOuterJoins(): Unit \ Assert =
    // RIGHT JOIN keeps every b row; b 13 has no a
    Assert.assertEq(expected = Ok(Vector#{ct("one"), ci(10i64)} :: Vector#{ct("one"), ci(11i64)} :: Vector#{ct("two"), ci(12i64)} :: Vector#{Value.Null, ci(13i64)} :: Nil),
        crows("SELECT a.name, b.id FROM a RIGHT JOIN b ON b.a_id = a.id ORDER BY b.id"));
    // FULL JOIN keeps both sides' unmatched rows (NULL sorts first)
    Assert.assertEq(expected = Ok(Vector#{Value.Null, ci(13i64)} :: Vector#{ci(1i64), ci(10i64)} :: Vector#{ci(1i64), ci(11i64)} :: Vector#{ci(2i64), ci(12i64)} :: Vector#{ci(3i64), Value.Null} :: Nil),
        crows("SELECT a.id, b.id FROM a FULL JOIN b ON b.a_id = a.id ORDER BY a.id, b.id"));
    Assert.assertEq(expected = Ok(Vector#{ci(5i64)} :: Nil), crows("SELECT COUNT(*) FROM a FULL OUTER JOIN b ON b.a_id = a.id"));
    // a WHERE on the left side is applied after a RIGHT JOIN, not pushed below it
    Assert.assertEq(expected = Ok(Vector#{ci(10i64)} :: Vector#{ci(11i64)} :: Nil),
        crows("SELECT b.id FROM a RIGHT JOIN b ON b.a_id = a.id WHERE a.name = 'one' ORDER BY b.id"));
    Assert.assertEq(expected = Ok(Vector#{ci(13i64)} :: Nil),
        crows("SELECT b.id FROM a RIGHT JOIN b ON b.a_id = a.id WHERE a.id IS NULL"));
    // an inner join before a RIGHT JOIN: its conjuncts still go into its ON
    Assert.assertEq(expected = Ok(Vector#{ct("one"), ci(10i64)} :: Vector#{ct("one"), ci(11i64)} :: Vector#{Value.Null, ci(12i64)} :: Vector#{Value.Null, ci(13i64)} :: Nil),
        crows("SELECT x.name, b.id FROM a x JOIN a y ON y.id = x.id AND x.id = 1 RIGHT JOIN b ON b.a_id = x.id ORDER BY b.id"))

@Test
def compoundErrors(): Unit \ Assert =
    let err = sql -> match cq(sql) { case Err(e) => SqlError.message(e) case Ok(_) => "ok" };
    Assert.assertEq(expected = "runtime error: SELECTs to the left and right of UNION do not have the same number of result columns", err("SELECT id, name FROM a UNION SELECT id FROM a"));
    Assert.assertEq(expected = "runtime error: ORDER BY term does not match any column in the result set", err("SELECT id FROM a UNION SELECT a_id FROM b ORDER BY id + 1"));
    Assert.assertEq(expected = "runtime error: no such column: nope", err("SELECT id FROM a UNION SELECT a_id FROM b ORDER BY nope"))
