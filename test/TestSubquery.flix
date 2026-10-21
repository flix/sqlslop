// Subqueries in expressions on the `joins` fixture:
// a(id, name) = (1,'one') (2,'two') (3,'three')
// b(id, a_id, v) = (10,1,1.5) (11,1,2.5) (12,2,NULL) (13,99,4.0)
use SqlSlop.Exec
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.SqlError.SqlError
use SqlSlop.Value.Value

def sq(sql: String): Result[SqlError, List[Vector[Value]]] =
    run {
        snd(Exec.runSql(sql))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult

def si(x: Int64): Value = Value.Integer(x)
def st(x: String): Value = Value.Text(x)
def sr(x: Float64): Value = Value.Real(x)

@Test
def subqueryUncorrelated(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{si(1i64)} :: Vector#{si(2i64)} :: Nil), sq("SELECT id FROM a WHERE id IN (SELECT a_id FROM b) ORDER BY id"));
    Assert.assertEq(expected = Ok(Vector#{si(3i64)} :: Nil), sq("SELECT id FROM a WHERE id NOT IN (SELECT a_id FROM b)"));
    Assert.assertEq(expected = Ok(Vector#{si(4i64), si(2i64), st("one")} :: Nil),
        sq("SELECT (SELECT COUNT(*) FROM b), (SELECT MAX(id) FROM a WHERE id < 3), (SELECT name FROM a ORDER BY id LIMIT 1)"));
    Assert.assertEq(expected = Ok(Vector#{si(13i64)} :: Nil), sq("SELECT id FROM b WHERE v = (SELECT MAX(v) FROM b)"));
    Assert.assertEq(expected = Ok(Vector#{si(1i64), si(1i64)} :: Nil), sq("SELECT EXISTS (SELECT 1 FROM b WHERE v IS NULL), NOT EXISTS (SELECT 1 FROM b WHERE v > 10)"));
    // a scalar subquery with no rows is NULL; with several rows, the first
    Assert.assertEq(expected = Ok(Vector#{Value.Null, si(1i64)} :: Nil), sq("SELECT (SELECT id FROM a WHERE id > 9), (SELECT id FROM a ORDER BY id)"))

@Test
def subqueryThreeValuedIn(): Unit \ Assert =
    // b.v contains a NULL: NOT IN over it can never be true, IN can
    Assert.assertEq(expected = Ok(Nil), sq("SELECT id FROM a WHERE 9.9 NOT IN (SELECT v FROM b)"));
    Assert.assertEq(expected = Ok(Vector#{si(1i64)} :: Vector#{si(2i64)} :: Vector#{si(3i64)} :: Nil), sq("SELECT id FROM a WHERE 1.5 IN (SELECT v FROM b) ORDER BY id"));
    Assert.assertEq(expected = Ok(Vector#{Value.Null, Value.Null, si(0i64), si(1i64)} :: Nil),
        sq("SELECT NULL IN (SELECT id FROM a), 9.9 IN (SELECT v FROM b), 9.9 IN (SELECT id FROM a), 2 IN (SELECT id FROM a)"));
    // the subquery column's affinity applies to the subject: '1' matches integer ids
    Assert.assertEq(expected = Ok(Vector#{si(1i64)} :: Nil), sq("SELECT 1 FROM a WHERE '1' IN (SELECT id FROM a) LIMIT 1"))

@Test
def subqueryCorrelated(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{st("one"), si(2i64)} :: Vector#{st("two"), si(1i64)} :: Vector#{st("three"), si(0i64)} :: Nil),
        sq("SELECT name, (SELECT COUNT(*) FROM b WHERE b.a_id = a.id) FROM a ORDER BY id"));
    Assert.assertEq(expected = Ok(Vector#{st("one")} :: Vector#{st("two")} :: Nil),
        sq("SELECT name FROM a WHERE EXISTS (SELECT 1 FROM b WHERE b.a_id = a.id) ORDER BY id"));
    Assert.assertEq(expected = Ok(Vector#{st("three")} :: Nil),
        sq("SELECT name FROM a WHERE NOT EXISTS (SELECT 1 FROM b WHERE b.a_id = a.id)"));
    // unqualified names resolve to the inner table first, then the outer
    Assert.assertEq(expected = Ok(Vector#{si(1i64), sr(2.5f64)} :: Vector#{si(2i64), Value.Null} :: Vector#{si(3i64), Value.Null} :: Nil),
        sq("SELECT id, (SELECT MAX(v) FROM b WHERE a_id = a.id) FROM a ORDER BY id"));
    // correlated subquery in HAVING and in ORDER BY
    Assert.assertEq(expected = Ok(Vector#{si(1i64)} :: Nil),
        sq("SELECT a_id FROM b GROUP BY a_id HAVING COUNT(*) = (SELECT COUNT(*) FROM b b2 WHERE b2.a_id = b.a_id) AND a_id IN (SELECT id FROM a WHERE name = 'one')"));
    Assert.assertEq(expected = Ok(Vector#{st("three")} :: Vector#{st("two")} :: Vector#{st("one")} :: Nil),
        sq("SELECT name FROM a ORDER BY (SELECT COUNT(*) FROM b WHERE b.a_id = a.id), id"));
    // two levels of nesting: the innermost reads the outermost
    Assert.assertEq(expected = Ok(Vector#{st("one")} :: Nil),
        sq("SELECT name FROM a WHERE EXISTS (SELECT 1 FROM b WHERE b.a_id = a.id AND EXISTS (SELECT 1 FROM b b2 WHERE b2.a_id = a.id AND b2.id <> b.id))"))

@Test
def subqueryErrors(): Unit \ Assert =
    let err = sql -> match sq(sql) { case Err(e) => SqlError.message(e) case Ok(_) => "ok" };
    Assert.assertEq(expected = "runtime error: sub-select returns 2 columns - expected 1", err("SELECT (SELECT id, name FROM a)"));
    Assert.assertEq(expected = "runtime error: sub-select returns 2 columns - expected 1", err("SELECT 1 WHERE 1 IN (SELECT id, name FROM a)"));
    Assert.assertEq(expected = "runtime error: no such column: nope", err("SELECT 1 FROM a WHERE EXISTS (SELECT nope FROM b)"));
    Assert.assertEq(expected = "runtime error: no such column: b.v", err("SELECT (SELECT 1 FROM a) FROM a WHERE b.v = 1"))

///
/// A correlated subquery keyed on the outer row reaches the inner table
/// through its index, like a join would.
///
@Test
def subqueryCorrelatedUsesIndex(): Unit \ {Assert, Fs.FileRead} =
    let reads = sql -> run {
        let ((_, rows), n) = Pager.withCounting(() -> Pager.withCache(() -> Exec.runSql(sql)));
        (List.length(rows), n)
    } with Pager.runWithFileRead(chinookPath())
      with Fail.toResult;
    match (reads("SELECT al.Title, (SELECT COUNT(*) FROM Track t WHERE t.AlbumId = al.AlbumId) AS n FROM Album al WHERE al.ArtistId = 1"),
           reads("SELECT al.Title, (SELECT COUNT(*) FROM Track t WHERE t.AlbumId + 0 = al.AlbumId) AS n FROM Album al WHERE al.ArtistId = 1")) {
        case (Ok((n1, seek)), Ok((n2, scan))) =>
            Assert.assertEq(expected = 2, n1);
            Assert.assertEq(expected = n1, n2);
            Assert.assertTrueWithMsg(seek * 5 < scan, "correlated subquery read ${seek} pages, scan ${scan}")
        case (x, y) => Assert.fail("${x} ${y}")
    }
