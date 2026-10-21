use SqlSlop.Fail
use SqlSlop.Record
use SqlSlop.SqlError.SqlError
use SqlSlop.Value.Value

def recordOf(hex: String): Result[SqlError, Vector[Value]] = match Util.Codec.decodeHex(hex) {
    case Ok(v)  => Fail.toResult(() -> Record.decode(v))
    case Err(m) => bug!(m)
}

def real(s: String): Value = match Float64.fromString(s) {
    case Some(f) => Value.Real(f)
    case None    => bug!("bad float literal ${s}")
}

@Test
def recordSerialTypeSizes(): Unit \ Assert =
    Assert.assertEq(expected = 0, Record.serialTypeSize(0i64));
    Assert.assertEq(expected = 6, Record.serialTypeSize(5i64));
    Assert.assertEq(expected = 8, Record.serialTypeSize(7i64));
    Assert.assertEq(expected = 0, Record.serialTypeSize(9i64));
    Assert.assertEq(expected = 0, Record.serialTypeSize(12i64));
    Assert.assertEq(expected = 0, Record.serialTypeSize(13i64));
    Assert.assertEq(expected = 5, Record.serialTypeSize(22i64));
    Assert.assertEq(expected = 5, Record.serialTypeSize(23i64))

@Test
def recordNullZeroOne(): Unit \ Assert =
    // header size 4, serial types 0, 8, 9; empty body
    Assert.assertEq(expected = Ok(Vector#{Value.Null, Value.Integer(0i64), Value.Integer(1i64)}), recordOf("04000809"))

@Test
def recordIntegerWidths(): Unit \ Assert =
    // 1, 2, 3, 4, 6, 8-byte ints: -1 in every width, then max positive 8-byte.
    let hex = "08" + "01020304050606" + "ff" + "ffff" + "ffffff" + "ffffffff" + "ffffffffffff" + "ffffffffffffffff" + "7fffffffffffffff";
    Assert.assertEq(expected = Ok(Vector#{
        Value.Integer(-1i64), Value.Integer(-1i64), Value.Integer(-1i64), Value.Integer(-1i64),
        Value.Integer(-1i64), Value.Integer(-1i64), Value.Integer(9223372036854775807i64)}), recordOf(hex))

@Test
def recordTextAndBlob(): Unit \ Assert =
    // text "hi" = serial 13 + 2*2 = 17 (0x11); blob 3 bytes = 12 + 6 = 18 (0x12); empty text = 13; empty blob = 12
    Assert.assertEq(expected = Ok(Vector#{Value.Text("hi"), Value.Blob(Vector#{1i8, 2i8, 3i8}), Value.Text(""), Value.Blob(Vector#{})}),
        recordOf("05" + "11120d0c" + "6869" + "010203"))

@Test
def recordReal(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Vector#{Value.Real(0.99f64)}), recordOf("02073fefae147ae147ae"))

@Test
def recordLongHeaderVarint(): Unit \ Assert =
    // A 200-byte text needs serial type 413 = 0x819d (two-byte varint); header is 3 bytes.
    let body = String.repeat(200, "61");
    match recordOf("03831d" + body) {
        case Ok(v)  => Assert.assertEq(expected = Vector#{Value.Text(String.repeat(200, "a"))}, v)
        case Err(e) => Assert.fail(SqlError.message(e))
    }

@Test
def recordRejectsTruncatedBody(): Unit \ Assert = match recordOf("0211" + "68") {
    case Err(SqlError.Corrupt(_)) => ()
    case other                    => Assert.fail("expected Corrupt, got ${other}")
}

@Test
def recordRejectsReservedSerialTypes(): Unit \ Assert =
    Assert.assertTrue(Result.isErr(recordOf("020a")));
    Assert.assertTrue(Result.isErr(recordOf("020b")))

@Test
def recordRejectsEmptyPayload(): Unit \ Assert = Assert.assertTrue(Result.isErr(recordOf("")))

@Test
def recordRejectsHeaderLargerThanPayload(): Unit \ Assert = Assert.assertTrue(Result.isErr(recordOf("0900")))

///
/// The rows the generator inserted into the `tiny` fixture, decoded from
/// the table b-tree. The `INTEGER PRIMARY KEY` column `id` is stored as
/// NULL in the record and comes back as the rowid instead.
///
@Test
def recordTinyFixtureRows(): Unit \ Assert =
    let result = run {
        SqlSlop.Emit.collect(() -> SqlSlop.BTree.tableScan(2))
            |> List.map(row -> { let (rowid, payload) = row; (rowid, Record.decode(payload)) })
    } with SqlSlop.Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    let blob = s -> match Util.Codec.decodeHex(s) { case Ok(v) => Value.Blob(v) case Err(m) => bug!(m) };
    let expected =
        (-7i64, Vector#{Value.Null, Value.Text("negative rowid"), real("1e300"), blob("ffffffff"), Value.Integer(32767i64)}) ::
        (1i64, Vector#{Value.Null, Value.Text("alpha"), Value.Real(0.99f64), blob("000102"), Value.Integer(0i64)}) ::
        (2i64, Vector#{Value.Null, Value.Text("Antônio Carlos Jobim"), Value.Real(-1.5f64), Value.Null, Value.Integer(1i64)}) ::
        (3i64, Vector#{Value.Null, Value.Null, Value.Null, blob(""), Value.Null}) ::
        (1000000i64, Vector#{Value.Null, Value.Text(""), real("5e-324"), blob("626c6f62"), Value.Integer(-129i64)}) :: Nil;
    Assert.assertEq(expected = Ok(expected), result)

@Test
def valueShow(): Unit \ Assert =
    Assert.assertEq(expected = "NULL", SqlSlop.Value.show(Value.Null));
    Assert.assertEq(expected = "-5", SqlSlop.Value.show(Value.Integer(-5i64)));
    Assert.assertEq(expected = "'it''s'", SqlSlop.Value.show(Value.Text("it's")));
    Assert.assertEq(expected = "X'00ff'", SqlSlop.Value.show(Value.Blob(Vector#{0i8, -1i8})));
    Assert.assertEq(expected = "real", SqlSlop.Value.typeName(Value.Real(1.0f64)))
