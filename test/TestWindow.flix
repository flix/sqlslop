// Window functions on the `joins` fixture:
// a(id, name) = (1,'one') (2,'two') (3,'three')
// b(id, a_id, v) = (10,1,1.5) (11,1,2.5) (12,2,NULL) (13,99,4.0)
use SqlSlop.Exec
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.SqlError.SqlError
use SqlSlop.Value.Value

def nq(sql: String): Result[SqlError, List[Vector[Value]]] =
    run {
        snd(Exec.runSql(sql))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult

def ni(x: Int64): Value = Value.Integer(x)
def nr(x: Float64): Value = Value.Real(x)
def nt(x: String): Value = Value.Text(x)

@Test
def windowRanking(): Unit \ Assert =
    Assert.assertEq(expected = Ok(
        Vector#{ni(10i64), ni(1i64), ni(1i64), ni(1i64)} :: Vector#{ni(11i64), ni(2i64), ni(2i64), ni(2i64)} ::
        Vector#{ni(12i64), ni(1i64), ni(1i64), ni(1i64)} :: Vector#{ni(13i64), ni(1i64), ni(1i64), ni(1i64)} :: Nil),
        nq("SELECT id, row_number() OVER (PARTITION BY a_id ORDER BY id), rank() OVER (PARTITION BY a_id ORDER BY id), dense_rank() OVER (PARTITION BY a_id ORDER BY id) FROM b ORDER BY id"));
    // ties: rank skips, dense_rank does not; percent_rank and cume_dist
    Assert.assertEq(expected = Ok(
        Vector#{ni(1i64), ni(1i64), ni(1i64), nr(0.0f64), nr(0.5f64)} :: Vector#{ni(1i64), ni(1i64), ni(1i64), nr(0.0f64), nr(0.5f64)} ::
        Vector#{ni(2i64), ni(3i64), ni(2i64), nr(0.6666666666666666f64), nr(0.75f64)} :: Vector#{ni(99i64), ni(4i64), ni(3i64), nr(1.0f64), nr(1.0f64)} :: Nil),
        nq("SELECT a_id, rank() OVER (ORDER BY a_id), dense_rank() OVER (ORDER BY a_id), percent_rank() OVER (ORDER BY a_id), cume_dist() OVER (ORDER BY a_id) FROM b ORDER BY id"));
    Assert.assertEq(expected = Ok(Vector#{ni(10i64), ni(1i64)} :: Vector#{ni(11i64), ni(1i64)} :: Vector#{ni(12i64), ni(2i64)} :: Vector#{ni(13i64), ni(3i64)} :: Nil),
        nq("SELECT id, ntile(3) OVER (ORDER BY id) FROM b ORDER BY id"))

@Test
def windowFramesAndAggregates(): Unit \ Assert =
    // default frame: running sum including peers; whole partition without ORDER BY
    Assert.assertEq(expected = Ok(Vector#{ni(10i64), nr(1.5f64), nr(4.0f64)} :: Vector#{ni(11i64), nr(4.0f64), nr(4.0f64)} :: Vector#{ni(12i64), Value.Null, Value.Null} :: Vector#{ni(13i64), nr(4.0f64), nr(4.0f64)} :: Nil),
        nq("SELECT id, sum(v) OVER (PARTITION BY a_id ORDER BY id), sum(v) OVER (PARTITION BY a_id) FROM b ORDER BY id"));
    Assert.assertEq(expected = Ok(Vector#{ni(10i64), nr(1.5f64)} :: Vector#{ni(11i64), nr(4.0f64)} :: Vector#{ni(12i64), nr(4.0f64)} :: Vector#{ni(13i64), nr(8.0f64)} :: Nil),
        nq("SELECT id, sum(v) OVER (ORDER BY id) FROM b ORDER BY id"));
    // peers share the frame under RANGE, not under ROWS
    Assert.assertEq(expected = Ok(Vector#{ni(10i64), ni(2i64), ni(1i64)} :: Vector#{ni(11i64), ni(2i64), ni(2i64)} :: Vector#{ni(12i64), ni(3i64), ni(3i64)} :: Vector#{ni(13i64), ni(4i64), ni(4i64)} :: Nil),
        nq("SELECT id, count(*) OVER (ORDER BY a_id), count(*) OVER (ORDER BY a_id ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) FROM b ORDER BY id"));
    // explicit ROWS frames, including empty ones
    Assert.assertEq(expected = Ok(Vector#{ni(10i64), nr(2.0f64), Value.Null, ni(2i64)} :: Vector#{ni(11i64), nr(2.0f64), nr(1.5f64), ni(1i64)} :: Vector#{ni(12i64), nr(3.25f64), nr(4.0f64), ni(1i64)} :: Vector#{ni(13i64), nr(4.0f64), nr(2.5f64), ni(0i64)} :: Nil),
        nq("SELECT id, avg(v) OVER (ORDER BY id ROWS BETWEEN 1 PRECEDING AND 1 FOLLOWING), sum(v) OVER (ORDER BY id ROWS BETWEEN 2 PRECEDING AND 1 PRECEDING), count(v) OVER (ORDER BY id ROWS BETWEEN 1 FOLLOWING AND UNBOUNDED FOLLOWING) FROM b ORDER BY id"));
    Assert.assertEq(expected = Ok(Vector#{ni(10i64), nt("10")} :: Vector#{ni(11i64), nt("10,11")} :: Vector#{ni(12i64), nt("10,11,12")} :: Vector#{ni(13i64), nt("10,11,12,13")} :: Nil),
        nq("SELECT id, group_concat(id) OVER (ORDER BY id) FROM b ORDER BY id"))

@Test
def windowValueFunctions(): Unit \ Assert =
    Assert.assertEq(expected = Ok(
        Vector#{ni(10i64), Value.Null, nr(2.5f64), nr(1.5f64), nr(1.5f64), nr(4.0f64), Value.Null} ::
        Vector#{ni(11i64), nr(1.5f64), Value.Null, nr(1.5f64), nr(2.5f64), nr(4.0f64), nr(2.5f64)} ::
        Vector#{ni(12i64), nr(2.5f64), nr(4.0f64), nr(1.5f64), Value.Null, nr(4.0f64), nr(2.5f64)} ::
        Vector#{ni(13i64), Value.Null, nt("end"), nr(1.5f64), nr(4.0f64), nr(4.0f64), nr(2.5f64)} :: Nil),
        nq("SELECT id, lag(v) OVER (ORDER BY id), lead(v, 1, 'end') OVER (ORDER BY id), first_value(v) OVER (ORDER BY id), last_value(v) OVER (ORDER BY id), last_value(v) OVER (ORDER BY id ROWS BETWEEN UNBOUNDED PRECEDING AND UNBOUNDED FOLLOWING), nth_value(v, 2) OVER (ORDER BY id) FROM b ORDER BY id"));
    // named windows, aggregates of aggregates, DISTINCT over window results
    Assert.assertEq(expected = Ok(Vector#{ni(1i64), ni(2i64), ni(4i64), ni(1i64)} :: Vector#{ni(2i64), ni(1i64), ni(4i64), ni(2i64)} :: Vector#{ni(99i64), ni(1i64), ni(4i64), ni(2i64)} :: Nil),
        nq("SELECT a_id, count(*) AS n, sum(count(*)) OVER () AS total, rank() OVER w AS rk FROM b GROUP BY a_id WINDOW w AS (ORDER BY count(*) DESC) ORDER BY a_id"));
    Assert.assertEq(expected = Ok(Vector#{ni(1i64), ni(2i64)} :: Vector#{ni(2i64), ni(1i64)} :: Vector#{ni(99i64), ni(1i64)} :: Nil),
        nq("SELECT DISTINCT a_id, count(*) OVER (PARTITION BY a_id) FROM b ORDER BY a_id"));
    // ORDER BY a window result, and a window over a join
    Assert.assertEq(expected = Ok(Vector#{nt("two"), ni(12i64), ni(1i64)} :: Vector#{nt("one"), ni(10i64), ni(2i64)} :: Vector#{nt("one"), ni(11i64), ni(2i64)} :: Nil),
        nq("SELECT a.name, b.id, count(*) OVER (PARTITION BY a.id) AS n FROM a JOIN b ON b.a_id = a.id ORDER BY count(*) OVER (PARTITION BY a.id), b.id"))

@Test
def windowErrors(): Unit \ Assert =
    let err = sql -> match nq(sql) { case Err(e) => SqlError.message(e) case Ok(_) => "ok" };
    Assert.assertEq(expected = "runtime error: misuse of window function row_number()", err("SELECT 1 FROM b WHERE row_number() OVER () = 1"));
    Assert.assertEq(expected = "runtime error: no such window: w", err("SELECT rank() OVER w FROM b"));
    Assert.assertEq(expected = "runtime error: upper() may not be used as a window function", err("SELECT upper(v) OVER () FROM b"));
    Assert.assertEq(expected = "unsupported: RANGE frames with offsets", err("SELECT sum(v) OVER (ORDER BY id RANGE BETWEEN 1 PRECEDING AND CURRENT ROW) FROM b"))
