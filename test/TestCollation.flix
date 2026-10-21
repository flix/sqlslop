// Collations, GLOB, NULLS placement and the new functions on the `joins`
// fixture, whose table c(id, name COLLATE NOCASE, tag) holds
// (1,'AC/DC','x') (2,'ac/dc','y') (3,'Accept','z ') (4,'zed','Z') (5,NULL,NULL)
// with indexes c_name (NOCASE through the column) and c_tag_rtrim.
use SqlSlop.DateTime
use SqlSlop.Eval
use SqlSlop.Exec
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.Plan
use SqlSlop.Schema
use SqlSlop.SqlError.SqlError
use SqlSlop.Sql.Parser
use SqlSlop.Value.Value

def kq(sql: String): Result[SqlError, List[Vector[Value]]] =
    run {
        snd(Exec.runSql(sql))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult

def kexplain(sql: String): Result[SqlError, String] =
    run {
        Option.getWithDefault("", List.head(String.lines(String.trim(Plan.explain(Plan.plan(Parser.parseSelect(sql), Schema.load()))))))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.joins()))
      with Fail.toResult

def ki(x: Int64): Value = Value.Integer(x)
def kt(x: String): Value = Value.Text(x)

@Test
def collationColumnDefault(): Unit \ Assert =
    // the NOCASE column compares case-insensitively by default, and its index serves the seek
    Assert.assertEq(expected = Ok(Vector#{ki(1i64)} :: Vector#{ki(2i64)} :: Nil), kq("SELECT id FROM c WHERE name = 'ac/dc' ORDER BY id"));
    Assert.assertEq(expected = Ok("SEARCH c USING COVERING INDEX c_name (name=?)"), kexplain("SELECT id FROM c WHERE name = 'ac/dc'"));
    // an explicit BINARY on the comparison overrides the column and cannot use the NOCASE index
    Assert.assertEq(expected = Ok(Vector#{ki(2i64)} :: Nil), kq("SELECT id FROM c WHERE name = 'ac/dc' COLLATE BINARY"));
    Assert.assertEq(expected = Ok("SCAN c"), kexplain("SELECT id FROM c WHERE name = 'ac/dc' COLLATE BINARY"));
    // ORDER BY on the column is case-insensitive; with COLLATE BINARY upper case sorts first
    Assert.assertEq(expected = Ok(Vector#{Value.Null} :: Vector#{kt("AC/DC")} :: Vector#{kt("ac/dc")} :: Vector#{kt("Accept")} :: Vector#{kt("zed")} :: Nil),
        kq("SELECT name FROM c ORDER BY name, id"));
    Assert.assertEq(expected = Ok(Vector#{Value.Null} :: Vector#{kt("AC/DC")} :: Vector#{kt("Accept")} :: Vector#{kt("ac/dc")} :: Vector#{kt("zed")} :: Nil),
        kq("SELECT name FROM c ORDER BY name COLLATE BINARY, id"));
    // GROUP BY on the column folds case
    Assert.assertEq(expected = Ok(Vector#{ki(2i64)} :: Vector#{ki(1i64)} :: Vector#{ki(1i64)} :: Nil),
        kq("SELECT COUNT(*) FROM c WHERE name IS NOT NULL GROUP BY name ORDER BY name"));
    // RTRIM index on tag: trailing spaces ignored
    Assert.assertEq(expected = Ok(Vector#{ki(3i64)} :: Nil), kq("SELECT id FROM c WHERE tag = 'z' COLLATE RTRIM"));
    Assert.assertEq(expected = Ok("SEARCH c USING COVERING INDEX c_tag_rtrim (tag=?)"), kexplain("SELECT id FROM c WHERE tag = 'z' COLLATE RTRIM"));
    Assert.assertEq(expected = Ok(Nil), kq("SELECT id FROM c WHERE tag = 'z'"))

@Test
def collationErrors(): Unit \ Assert =
    let err = sql -> match kq(sql) { case Err(e) => SqlError.message(e) case Ok(_) => "ok" };
    Assert.assertEq(expected = "runtime error: no such collation sequence: utf16", err("SELECT 1 WHERE 'a' = 'b' COLLATE utf16"))

@Test
def collationNullsPlacement(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{kt("AC/DC")} :: Vector#{kt("ac/dc")} :: Vector#{kt("Accept")} :: Vector#{kt("zed")} :: Vector#{Value.Null} :: Nil),
        kq("SELECT name FROM c ORDER BY name NULLS LAST, id"));
    Assert.assertEq(expected = Ok(Vector#{Value.Null} :: Vector#{kt("zed")} :: Vector#{kt("Accept")} :: Vector#{kt("AC/DC")} :: Vector#{kt("ac/dc")} :: Nil),
        kq("SELECT name FROM c ORDER BY name DESC NULLS FIRST, id"))

@Test
def evalGlob(): Unit \ Assert =
    Assert.assertTrue(Eval.glob("a*", "abc"));
    Assert.assertFalse(Eval.glob("A*", "abc"));
    Assert.assertTrue(Eval.glob("a[0-9]", "a1"));
    Assert.assertTrue(Eval.glob("a[^0-9]", "ab"));
    Assert.assertFalse(Eval.glob("a[^0-9]", "a1"));
    Assert.assertTrue(Eval.glob("a[!b]c", "aXc"));
    Assert.assertFalse(Eval.glob("a?", "a"));
    Assert.assertTrue(Eval.glob("a[*]", "a*"));
    Assert.assertTrue(Eval.glob("*", ""));
    Assert.assertTrue(Eval.glob("[]]", "]"));
    Assert.assertTrue(Eval.glob("*[0-9]", "Nine Inch Nails 9"))

@Test
def dateTimeArithmetic(): Unit \ Assert =
    let d = (v, mods) -> Option.map(DateTime.dateTimeString, DateTime.resolve(Value.Text(v), List.map(m -> Value.Text(m), mods)));
    Assert.assertEq(expected = Some("2009-03-03 00:00:00"), d("2009-01-31", "+1 month" :: Nil));
    Assert.assertEq(expected = Some("2009-01-01 11:50:30"), d("2009-01-01 10:20:30", "+1.5 hours" :: Nil));
    Assert.assertEq(expected = Some("2008-12-31 00:00:00"), d("2009-01-01", "start of year" :: "-1 day" :: Nil));
    Assert.assertEq(expected = Some("2012-03-04 00:00:00"), d("2012-02-29", "weekday 0" :: Nil));
    Assert.assertEq(expected = Some("2012-02-29 13:45:00"), d("2012-02-29T13:45", Nil));
    Assert.assertEq(expected = Some("2000-01-01 13:45:06"), d("13:45:06", Nil));
    Assert.assertEq(expected = None, d("not a date", Nil));
    Assert.assertEq(expected = None, d("2012-02-29", "localtime" :: Nil));
    Assert.assertEq(expected = Some(2451545.0f64), Option.map(DateTime.julianDay, DateTime.parse(Value.Text("2000-01-01 12:00:00"))));
    Assert.assertEq(expected = Some(1230768000i64), Option.map(DateTime.unixEpoch, DateTime.parse(Value.Text("2009-01-01"))));
    Assert.assertEq(expected = Some(Some("2012|02|29|13|45|06|1330523106|060|3|06.789|2455987.072995243|%")),
        Option.map(dt -> DateTime.strftime("%Y|%m|%d|%H|%M|%S|%s|%j|%w|%f|%J|%%", dt), DateTime.parse(Value.Text("2012-02-29 13:45:06.789"))));
    Assert.assertEq(expected = Some("2009-01-02 00:00:00"), Option.map(DateTime.dateTimeString, DateTime.parse(Value.Real(2454833.5f64))))

@Test
def evalPrintfAndFunctions(): Unit \ Assert =
    let call = (name, args) -> Fail.toResult(() -> Eval.callFunction(name, args));
    Assert.assertEq(expected = Ok(kt("03.14|42|   42|42   |ff|FF|ab|        ab|ab        |%|7|abc")),
        call("printf", kt("%05.2f|%d|%5d|%-5d|%x|%X|%s|%10s|%-10s|%%|%i|%.3s") :: Value.Real(3.14159f64) :: ki(42i64) :: ki(42i64) :: ki(42i64) :: ki(255i64) :: ki(255i64) :: kt("ab") :: kt("ab") :: kt("ab") :: ki(7i64) :: kt("abcdef") :: Nil));
    Assert.assertEq(expected = Ok(kt("2.3")), call("printf", kt("%.1f") :: Value.Real(2.25f64) :: Nil));
    Assert.assertEq(expected = Ok(kt("-0042")), call("printf", kt("%05d") :: ki(-42i64) :: Nil));
    Assert.assertEq(expected = Ok(kt("x  y")), call("format", kt("%s %2s") :: kt("x") :: kt("y") :: Nil));
    Assert.assertEq(expected = Ok(kt("n")), call("iif", Value.Null :: kt("y") :: kt("n") :: Nil));
    Assert.assertEq(expected = Ok(ki(-1i64)), call("sign", Value.Real(-3.5f64) :: Nil));
    Assert.assertEq(expected = Ok(Value.Null), call("sign", kt("x") :: Nil));
    Assert.assertEq(expected = Ok(ki(233i64)), call("unicode", kt("é") :: Nil));
    Assert.assertEq(expected = Ok(kt("ABé")), call("char", ki(65i64) :: ki(66i64) :: ki(233i64) :: Nil));
    Assert.assertEq(expected = Ok(ki(2i64)), call("instr", Value.Blob(Vector#{1i8, 2i8, 3i8, 2i8, 3i8}) :: Value.Blob(Vector#{2i8, 3i8}) :: Nil));
    Assert.assertEq(expected = Ok(kt("2009-01-02")), call("date", kt("2009-01-01") :: kt("+1 day") :: Nil));
    Assert.assertEq(expected = Ok(Value.Null), call("date", kt("2009-01-01") :: kt("+1 fortnight") :: Nil))
