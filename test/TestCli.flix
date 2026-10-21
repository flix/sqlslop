// Output formats, error rendering, and the REPL driven by a scripted console.
use Sys.Console
use SqlSlop.Cli
use SqlSlop.Cli.Format
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.SqlError.SqlError
use SqlSlop.Value.Value

def cv(x: Int64): Value = Value.Integer(x)

@Test
def cliFormatCsv(): Unit \ Assert =
    let rows = Vector#{cv(1i64), Value.Text("plain")} :: Vector#{cv(2i64), Value.Text("a,b \"q\"")} :: Vector#{Value.Null, Value.Real(0.5f64)} :: Vector#{Value.Blob(Vector#{-1i8}), Value.Text("x\ny")} :: Nil;
    Assert.assertEq(expected = "id,\"na,me\"\n1,plain\n2,\"a,b \"\"q\"\"\"\n,0.5\nX'ff',\"x\ny\"\n",
        Cli.formatCsv(Vector#{"id", "na,me"}, rows))

@Test
def cliFormatJson(): Unit \ Assert =
    let rows = Vector#{cv(1i64), Value.Text("it's \"q\"\n"), Value.Real(1.5f64), Value.Null, Value.Blob(Vector#{0i8, -1i8})} :: Vector#{cv(2i64), Value.Text("é"), Value.Real(1.0e300f64), cv(-3i64), Value.Null} :: Nil;
    Assert.assertEq(expected = "[{\"id\":1,\"t\":\"it's \\\"q\\\"\\n\",\"r\":1.5,\"n\":null,\"b\":\"00ff\"},\n{\"id\":2,\"t\":\"é\",\"r\":1.0E300,\"n\":-3,\"b\":null}]\n",
        Cli.formatJson(Vector#{"id", "t", "r", "n", "b"}, rows));
    Assert.assertEq(expected = "[]\n", Cli.formatJson(Vector#{"id"}, Nil));
    // the output parses back as JSON
    Assert.assertTrue(Result.isOk(Util.Json.parse(Cli.formatJson(Vector#{"id", "t", "r", "n", "b"}, rows))))

@Test
def cliRenderParseError(): Unit \ Assert =
    Assert.assertEq(expected = "Error: parse error: expected FROM, found 'frm'\n  SELECT * frm t\n           ^\n",
        SqlError.render("SELECT * frm t", SqlError.Parse("expected FROM, found 'frm'", 9)));
    // on a later line of a multi-line statement
    Assert.assertEq(expected = "Error: parse error: boom\n  WHERE x ==\n          ^\n",
        SqlError.render("SELECT *\nFROM t\nWHERE x ==", SqlError.Parse("boom", 24)));
    Assert.assertEq(expected = "Error: runtime error: no such table: nope\n", SqlError.render("x", SqlError.Runtime("no such table: nope")))

///
/// Drives the REPL with scripted input over the `tiny` fixture and
/// captures stdout and stderr.
///
def session(input: List[String]): (String, String) \ Assert = region rc {
    let pending = Ref.fresh(rc, input);
    let out = MutList.empty(rc);
    let err = MutList.empty(rc);
    let result = run {
        Cli.repl(Format.Table)
    } with handler Console {
        def readln(k) = {
            let next = match Ref.get(pending) {
                case Nil => None
                case l :: rest => { Ref.put(rest, pending); Some(l) }
            };
            k(next)
        }
        def write(s, k) = { MutList.push(s, out); k() }
        def writeLine(s, k) = { MutList.push(s + "\n", out); k() }
        def writeErr(s, k) = { MutList.push(s, err); k() }
        def writeErrLine(s, k) = { MutList.push(s + "\n", err); k() }
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    match result {
        case Err(e) => Assert.fail(SqlSlop.SqlError.message(e))
        case Ok(()) => ()
    };
    (MutList.toList(out) |> String.intercalate(""), MutList.toList(err) |> String.intercalate(""))
}

@Test
def cliReplRunsStatementsAndDotCommands(): Unit \ Assert =
    let (out, err) = session(
        ".tables" ::
        "SELECT id, name FROM t" ::
        "  WHERE id > 0 ORDER BY id;" ::
        ".format csv" ::
        "SELECT id FROM t WHERE id < 0;" ::
        ".mode json" ::
        "SELECT name FROM t WHERE id = 2;" ::
        ".schema t" ::
        ".indexes" ::
        ".explain SELECT * FROM t WHERE rowid = 1" ::
        ".nosuch" ::
        "SELECT * frm t;" ::
        "SELECT nope FROM t;" ::
        ".format" ::
        ".quit" ::
        "SELECT 'not reached';" :: Nil);
    Assert.assertEq(expected =
        "sqlslop> t\n" +
        "sqlslop>     ...> id       name\n-------  --------------------\n1        alpha\n2        Antônio Carlos Jobim\n3\n1000000\n" +
        "sqlslop> sqlslop> id\n-7\n" +
        "sqlslop> sqlslop> [{\"name\":\"Antônio Carlos Jobim\"}]\n" +
        "sqlslop> CREATE TABLE t(\n        id INTEGER PRIMARY KEY, name TEXT, score REAL, data BLOB, flag INTEGER);\n" +
        "sqlslop> sqlslop>     SEARCH t USING INTEGER PRIMARY KEY (rowid=?)\n  FILTER\nPROJECT 5 columns\n" +
        "sqlslop> sqlslop> sqlslop> sqlslop> format: json\nsqlslop> ", out);
    Assert.assertEq(expected =
        "Error: unknown command .nosuch; try .help\n" +
        "Error: parse error: unexpected 'frm'\n  SELECT * frm t;\n           ^\n" +
        "Error: runtime error: no such column: nope\n", err)

@Test
def cliReplEndsAtEndOfInput(): Unit \ Assert =
    let (out, err) = session("SELECT 1 + 1 AS two;" :: Nil);
    Assert.assertEq(expected = "sqlslop> two\n---\n2\nsqlslop> \n", out);
    Assert.assertEq(expected = "", err)

@Test
def cliParseFormat(): Unit \ Assert =
    Assert.assertEq(expected = Some(Format.Json), Cli.parseFormat("JSON"));
    Assert.assertEq(expected = None, Cli.parseFormat("xml"))
