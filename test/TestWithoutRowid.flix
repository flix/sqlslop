// WITHOUT ROWID tables, covering indexes, sort elimination and prefix
// ranges on the `joins` fixture: w(k, n, v) PRIMARY KEY (k, n) WITHOUT ROWID
// holds ('a',1,'x') ('a',2,'y') ('b',1,'z') ('b',2,'x') ('c',5,'q') ('a',3,NULL),
// with index w_v on v; a(name) has index a_name; c(name NOCASE) has c_name.
use SqlSlop.Exec
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.Plan
use SqlSlop.Schema
use SqlSlop.SqlError.SqlError
use SqlSlop.Sql.Parser
use SqlSlop.Value.Value

def rq(sql: String): Result[SqlError, (Vector[String], List[Vector[Value]])] =
    run {
        Exec.runSql(sql)
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult

def rrows(sql: String): Result[SqlError, List[Vector[Value]]] = Result.map(snd, rq(sql))

def rplan(sql: String): Result[SqlError, String] =
    run {
        String.trim(Plan.explain(Plan.plan(Parser.parseSelect(sql), Schema.load())))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult

def rfirst(sql: String): Result[SqlError, String] = Result.map(text -> Option.getWithDefault("", List.head(String.lines(text))), rplan(sql))

def ri(x: Int64): Value = Value.Integer(x)
def rt(x: String): Value = Value.Text(x)

@Test
def withoutRowidScanAndColumns(): Unit \ Assert =
    match rq("SELECT * FROM w") {
        case Ok((cols, rows)) =>
            Assert.assertEq(expected = Vector#{"k", "n", "v"}, cols);
            // a full scan walks the primary-key b-tree, so rows come out in key order
            Assert.assertEq(expected =
                Vector#{rt("a"), ri(1i64), rt("x")} :: Vector#{rt("a"), ri(2i64), rt("y")} :: Vector#{rt("a"), ri(3i64), Value.Null} ::
                Vector#{rt("b"), ri(1i64), rt("z")} :: Vector#{rt("b"), ri(2i64), rt("x")} :: Vector#{rt("c"), ri(5i64), rt("q")} :: Nil, rows)
        case Err(e) => Assert.fail(SqlError.message(e))
    };
    Assert.assertEq(expected = Ok(Vector#{ri(6i64), ri(5i64)} :: Nil), rrows("SELECT COUNT(*), COUNT(v) FROM w"));
    let err = sql -> match rq(sql) { case Err(e) => SqlError.message(e) case Ok(_) => "ok" };
    Assert.assertEq(expected = "runtime error: no such column: rowid", err("SELECT rowid FROM w"))

@Test
def withoutRowidSeeks(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{rt("a"), ri(2i64), rt("y")} :: Nil), rrows("SELECT * FROM w WHERE k = 'a' AND n = 2"));
    Assert.assertEq(expected = Ok("SEARCH w USING PRIMARY KEY (k=? AND n=?)"), rfirst("SELECT * FROM w WHERE k = 'a' AND n = 2"));
    Assert.assertEq(expected = Ok(Vector#{ri(1i64)} :: Vector#{ri(2i64)} :: Nil), rrows("SELECT n FROM w WHERE k = 'b'"));
    Assert.assertEq(expected = Ok(Vector#{rt("b"), ri(2i64)} :: Vector#{rt("c"), ri(5i64)} :: Nil), rrows("SELECT k, n FROM w WHERE k >= 'b' AND n > 1"));
    // the secondary index carries the key: covering when only v, k, n are read, else a key seek
    Assert.assertEq(expected = Ok("SEARCH w USING COVERING INDEX w_v (v=?)"), rfirst("SELECT k, n FROM w WHERE v = 'x'"));
    Assert.assertEq(expected = Ok(Vector#{rt("a"), ri(1i64)} :: Vector#{rt("b"), ri(2i64)} :: Nil), rrows("SELECT k, n FROM w WHERE v = 'x' ORDER BY k"));
    Assert.assertEq(expected = Ok(Vector#{rt("b"), ri(1i64), rt("z")} :: Nil), rrows("SELECT * FROM w WHERE v = 'z'"));
    Assert.assertEq(expected = Ok(Vector#{ri(5i64)} :: Nil), rrows("SELECT n FROM w WHERE v = 'q'"));
    // joins and subqueries over a WITHOUT ROWID table
    Assert.assertEq(expected = Ok(Vector#{rt("one"), ri(3i64)} :: Nil), rrows("SELECT a.name, COUNT(*) FROM a JOIN w ON w.k = 'a' WHERE a.id = 1"));
    Assert.assertEq(expected = Ok(Vector#{rt("c")} :: Nil), rrows("SELECT DISTINCT k FROM w WHERE n = (SELECT MAX(n) FROM w)"))

@Test
def coveringIndexRows(): Unit \ Assert =
    // b_a_id covers a_id and the rowid; reading v needs the table
    Assert.assertEq(expected = Ok("SEARCH b USING COVERING INDEX b_a_id (a_id=?)"), rfirst("SELECT a_id, id FROM b WHERE a_id = 1"));
    Assert.assertEq(expected = Ok("SEARCH b USING INDEX b_a_id (a_id=?)"), rfirst("SELECT v FROM b WHERE a_id = 1"));
    Assert.assertEq(expected = Ok(Vector#{ri(1i64), ri(10i64)} :: Vector#{ri(1i64), ri(11i64)} :: Nil), rrows("SELECT a_id, id FROM b WHERE a_id = 1 ORDER BY id"));
    Assert.assertEq(expected = Ok(Vector#{ri(2i64)} :: Nil), rrows("SELECT COUNT(*) FROM b WHERE a_id = 1"));
    // a correlated subquery reading another column keeps the table access
    Assert.assertEq(expected = Ok("SEARCH b USING INDEX b_a_id (a_id=?)"), rfirst("SELECT id FROM b WHERE a_id = 1 AND EXISTS (SELECT 1 FROM a WHERE a.id = b.a_id AND b.v > 1)"))

@Test
def orderByThroughIndex(): Unit \ Assert =
    let hasSort = sql -> Result.map(text -> String.contains(substr = "SORT", text), rplan(sql));
    Assert.assertEq(expected = Ok(false), hasSort("SELECT * FROM a ORDER BY id"));
    Assert.assertEq(expected = Ok(true), hasSort("SELECT * FROM a ORDER BY id DESC"));
    Assert.assertEq(expected = Ok(true), hasSort("SELECT * FROM a ORDER BY name"));
    Assert.assertEq(expected = Ok(false), hasSort("SELECT id FROM b WHERE a_id = 1 ORDER BY id"));
    Assert.assertEq(expected = Ok(false), hasSort("SELECT k, n FROM w WHERE k >= 'b' ORDER BY k, n"));
    Assert.assertEq(expected = Ok(false), hasSort("SELECT n FROM w WHERE k = 'a' ORDER BY n"));
    Assert.assertEq(expected = Ok(true), hasSort("SELECT * FROM w ORDER BY v"));
    Assert.assertEq(expected = Ok(true), hasSort("SELECT * FROM a JOIN b ON b.a_id = a.id ORDER BY a.id"));
    Assert.assertEq(expected = Ok(Vector#{ri(1i64)} :: Vector#{ri(2i64)} :: Vector#{ri(3i64)} :: Nil), rrows("SELECT id FROM a ORDER BY id"));
    Assert.assertEq(expected = Ok(Vector#{rt("b"), ri(1i64)} :: Vector#{rt("b"), ri(2i64)} :: Vector#{rt("c"), ri(5i64)} :: Nil), rrows("SELECT k, n FROM w WHERE k >= 'b' ORDER BY k, n"))

@Test
def prefixRanges(): Unit \ Assert =
    Assert.assertEq(expected = Ok("SEARCH c USING COVERING INDEX c_name (name>=? AND name<?)"), rfirst("SELECT id FROM c WHERE name LIKE 'ac%'"));
    Assert.assertEq(expected = Ok(Vector#{ri(1i64)} :: Vector#{ri(2i64)} :: Vector#{ri(3i64)} :: Nil), rrows("SELECT id FROM c WHERE name LIKE 'ac%' ORDER BY id"));
    Assert.assertEq(expected = Ok("SEARCH a USING COVERING INDEX a_name (name>=? AND name<?)"), rfirst("SELECT id FROM a WHERE name GLOB 'o*'"));
    Assert.assertEq(expected = Ok(Vector#{rt("one")} :: Nil), rrows("SELECT name FROM a WHERE name GLOB 'o*'"));
    // a BINARY index cannot serve a case-insensitive LIKE; a leading wildcard has no prefix
    Assert.assertEq(expected = Ok("SCAN a"), rfirst("SELECT id FROM a WHERE name LIKE 'o%'"));
    Assert.assertEq(expected = Ok("SCAN c"), rfirst("SELECT id FROM c WHERE name LIKE '%c'"));
    Assert.assertEq(expected = Ok(Vector#{rt("one")} :: Nil), rrows("SELECT name FROM a WHERE name LIKE 'o%'"))
