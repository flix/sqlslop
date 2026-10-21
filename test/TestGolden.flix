// Differential tests: every query in tools/golden_queries.txt was run by
// Python's sqlite3 (tools/golden.py) and its result stored in
// test/golden/chinook.json. The engine must reproduce it exactly.
use SqlSlop.Exec
use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.SqlError.SqlError
use SqlSlop.Value.Value
use Util.Json.Json

pub def goldenPath(): String = "test/golden/chinook.json"

///
/// Queries the engine cannot run yet; they stay in the golden file so the
/// next milestone can switch them on.
///
def expectedUnsupported(sql: String): Bool =
    String.contains(substr = "COUNT(*)", sql)

def decodeValue(j: Json): Value = match j {
    case Json.JNull      => Value.Null
    case Json.JString(s) => Value.Text(s)
    case Json.JNumber(n) => match Int64.fromString("${n}") {
        case Some(i) => Value.Integer(i)
        case None    => bug!("golden integer out of range: ${n}")
    }
    case Json.JObject(m) => match (Map.get("real", m), Map.get("blob", m)) {
        case (Some(Json.JString(repr)), _) => match Float64.fromString(repr) {
            case Some(f) => Value.Real(f)
            case None    => bug!("golden real: ${repr}")
        }
        case (_, Some(Json.JString(hex))) => match Util.Codec.decodeHex(hex) {
            case Ok(b)  => Value.Blob(b)
            case Err(msg) => bug!("golden blob: ${msg}")
        }
        case _ => bug!("golden object with unknown keys")
    }
    case other => bug!("unexpected golden value ${other}")
}

def strings(j: Json): List[String] = match j {
    case Json.JArray(v) => Vector.toList(Vector.map(x -> match x { case Json.JString(s) => s case _ => "?" }, v))
    case _ => Nil
}

def rows(j: Json): List[Vector[Value]] = match j {
    case Json.JArray(v) => Vector.toList(Vector.map(r -> match r {
        case Json.JArray(cells) => Vector.map(decodeValue, cells)
        case _ => Vector#{}
    }, v))
    case _ => Nil
}

///
/// Bit-exact value equality: reals compare by their printed form so that
/// -0.0 and 0.0 differ and NaN equals NaN.
///
def sameValue(a: Value, b: Value): Bool = match (a, b) {
    case (Value.Real(x), Value.Real(y)) => Float64.toString(x) == Float64.toString(y)
    case _ => a == b
}

def sameRow(a: Vector[Value], b: Vector[Value]): Bool =
    Vector.length(a) == Vector.length(b) and Vector.forAll(p -> sameValue(fst(p), snd(p)), Vector.zip(a, b))

def showRow(r: Vector[Value]): String = Vector.toList(Vector.map(SqlSlop.Value.show, r)) |> String.intercalate(", ")

def firstDifference(expected: List[Vector[Value]], actual: List[Vector[Value]]): Option[String] = match (expected, actual) {
    case (Nil, Nil) => None
    case (e :: _, Nil) => Some("missing row: ${showRow(e)}")
    case (Nil, a :: _) => Some("extra row: ${showRow(a)}")
    case (e :: es, a :: more) => if (sameRow(e, a)) firstDifference(es, more) else Some("expected [${showRow(e)}] got [${showRow(a)}]")
}

@Test
def goldenChinook(): Unit \ {Assert, Fs.FileRead} = match Fs.FileRead.read(goldenPath()) {
    case Err(e) => Assert.fail("${e}")
    case Ok(text) => match Util.Json.parse(text) {
        case Err(e) => Assert.fail("golden json: ${e}")
        case Ok(Json.JArray(entries)) =>
            let failures = run {
                Vector.toList(entries) |> List.filterMap(entry -> match entry {
                    case Json.JObject(m) =>
                        let sql = match Map.get("sql", m) { case Some(Json.JString(s)) => s case _ => "" };
                        let cols = Option.map(strings, Map.get("columns", m)) |> Option.getWithDefault(Nil);
                        let expected = Option.map(rows, Map.get("rows", m)) |> Option.getWithDefault(Nil);
                        match Fail.toResult(() -> Exec.runSql(sql)) {
                            case Err(SqlError.Unsupported(_)) if expectedUnsupported(sql) => None
                            case Err(e) => Some("${sql}\n    ${SqlError.message(e)}")
                            case Ok((actualCols, actual)) =>
                                if (Vector.toList(actualCols) != cols) Some("${sql}\n    columns: expected ${cols} got ${Vector.toList(actualCols)}")
                                else Option.map(d -> "${sql}\n    ${d}", firstDifference(expected, actual))
                        }
                    case _ => Some("malformed golden entry")
                })
            } with Pager.withCache
              with Pager.runWithFileRead(chinookPath())
              with Fail.toResult;
            match failures {
                case Err(e) => Assert.fail(SqlError.message(e))
                case Ok(Nil) => Assert.assertTrue(Vector.length(entries) > 40)
                case Ok(fs) => Assert.fail("${List.length(fs)} of ${Vector.length(entries)} golden queries differ:\n  " + String.intercalate("\n  ", fs))
            }
        case Ok(_) => Assert.fail("golden json is not an array")
    }
}
