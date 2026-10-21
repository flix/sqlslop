use SqlSlop.Bytes

def hexBytes(s: String): Vector[Int8] = match Util.Codec.decodeHex(s) {
    case Ok(v)  => v
    case Err(m) => bug!(m)
}

@Test
def bytesU8MasksSignExtension(): Unit \ Assert =
    let v = hexBytes("00ff7f80");
    Assert.assertEq(expected = 0, Bytes.u8(0, v));
    Assert.assertEq(expected = 255, Bytes.u8(1, v));
    Assert.assertEq(expected = 127, Bytes.u8(2, v));
    Assert.assertEq(expected = 128, Bytes.u8(3, v))

@Test
def bytesU16be(): Unit \ Assert =
    let v = hexBytes("0001ffff0200");
    Assert.assertEq(expected = 1, Bytes.u16be(0, v));
    Assert.assertEq(expected = 65535, Bytes.u16be(2, v));
    Assert.assertEq(expected = 512, Bytes.u16be(4, v))

@Test
def bytesU32beIsUnsigned(): Unit \ Assert =
    let v = hexBytes("ffffffff00000412");
    Assert.assertEq(expected = 4294967295i64, Bytes.u32be(0, v));
    Assert.assertEq(expected = 1042i64, Bytes.u32be(4, v))

@Test
def bytesI32beIsSigned(): Unit \ Assert =
    let v = hexBytes("ffffffff7fffffff80000000");
    Assert.assertEq(expected = -1, Bytes.i32be(0, v));
    Assert.assertEq(expected = 2147483647, Bytes.i32be(4, v));
    Assert.assertEq(expected = -2147483648, Bytes.i32be(8, v))

@Test
def bytesI64be(): Unit \ Assert =
    let v = hexBytes("0000000000000001ffffffffffffffff7fffffffffffffff8000000000000000");
    Assert.assertEq(expected = 1i64, Bytes.i64be(0, v));
    Assert.assertEq(expected = -1i64, Bytes.i64be(8, v));
    Assert.assertEq(expected = 9223372036854775807i64, Bytes.i64be(16, v));
    Assert.assertEq(expected = -9223372036854775808i64, Bytes.i64be(24, v))

@Test
def bytesVarintOneByte(): Unit \ Assert =
    Assert.assertEq(expected = (0i64, 1), Bytes.varint(0, hexBytes("00")));
    Assert.assertEq(expected = (127i64, 1), Bytes.varint(0, hexBytes("7f")))

@Test
def bytesVarintTwoBytes(): Unit \ Assert =
    Assert.assertEq(expected = (128i64, 2), Bytes.varint(0, hexBytes("8100")));
    Assert.assertEq(expected = (16383i64, 2), Bytes.varint(0, hexBytes("ff7f")));
    // offset is honoured
    Assert.assertEq(expected = (300i64, 2), Bytes.varint(1, hexBytes("00822c")))

@Test
def bytesVarintThreeBytes(): Unit \ Assert =
    Assert.assertEq(expected = (16384i64, 3), Bytes.varint(0, hexBytes("818000")));
    Assert.assertEq(expected = (2097151i64, 3), Bytes.varint(0, hexBytes("ffff7f")))

@Test
def bytesVarintNineBytes(): Unit \ Assert =
    // The ninth byte contributes all eight bits.
    Assert.assertEq(expected = (-1i64, 9), Bytes.varint(0, hexBytes("ffffffffffffffffff")));
    Assert.assertEq(expected = (-129i64, 9), Bytes.varint(0, hexBytes("ffffffffffffffff7f")));
    Assert.assertEq(expected = (9223372036854775807i64, 9),
        Bytes.varint(0, hexBytes("bfffffffffffffffff")));
    Assert.assertEq(expected = (-9223372036854775808i64, 9),
        Bytes.varint(0, hexBytes("c08080808080808000")))

@Test
def bytesVarintDoesNotReadPastNinthByte(): Unit \ Assert =
    // The eighth byte holds bits 15..8, the ninth byte bits 7..0.
    Assert.assertEq(expected = (256i64, 9), Bytes.varint(0, hexBytes("808080808080808100")));
    Assert.assertEq(expected = (512i64, 9), Bytes.varint(0, hexBytes("808080808080808200")))

///
/// Every vector encoded by SQLite's `putVarint` algorithm must decode to its
/// value and consume exactly its length.
///
@Test
def bytesVarintMatchesPythonVectors(): Unit \ Assert =
    List.forEach(pair -> {
        let (hex, value) = pair;
        let encoded = hexBytes(hex);
        // Surround with 0xFF noise to check that the offset and length are honoured.
        let padded = Vector.append(Vector#{-1i8}, Vector.append(encoded, Vector#{-1i8}));
        Assert.assertEqWithMsg(expected = (value, Vector.length(encoded)), Bytes.varint(1, padded), hex)
    }, Fixtures.varintVectors())

@Test
def bytesFloat64Constants(): Unit \ Assert =
    Assert.assertEq(expected = 1.0f64, Bytes.float64be(0, hexBytes("3ff0000000000000")));
    Assert.assertEq(expected = -2.0f64, Bytes.float64be(0, hexBytes("c000000000000000")));
    Assert.assertEq(expected = 0.99f64, Bytes.float64be(0, hexBytes("3fefae147ae147ae")));
    Assert.assertEq(expected = 0.0f64, Bytes.float64be(0, hexBytes("0000000000000000")))

@Test
def bytesFloat64NegativeZeroKeepsSign(): Unit \ Assert =
    Assert.assertEq(expected = "-0.0", Float64.toString(Bytes.float64be(0, hexBytes("8000000000000000"))))

@Test
def bytesFloat64Specials(): Unit \ Assert =
    Assert.assertEq(expected = Float64.positiveInfinity(), Bytes.float64be(0, hexBytes("7ff0000000000000")));
    Assert.assertEq(expected = Float64.negativeInfinity(), Bytes.float64be(0, hexBytes("fff0000000000000")));
    Assert.assertTrue(Float64.isNan(Bytes.float64be(0, hexBytes("7ff8000000000000"))));
    Assert.assertTrue(Float64.isNan(Bytes.float64be(0, hexBytes("7ff0000000000001"))))

@Test
def bytesFloat64Subnormals(): Unit \ Assert =
    Assert.assertEq(expected = Float64.minPositiveValue(), Bytes.float64be(0, hexBytes("0000000000000001")));
    Assert.assertEq(expected = Float64.maxValue(), Bytes.float64be(0, hexBytes("7fefffffffffffff")))

///
/// Every vector written by Python's `struct.pack('>d', x)` must decode to
/// the double that `repr(x)` denotes.
///
@Test
def bytesFloat64MatchesPythonVectors(): Unit \ Assert =
    List.forEach(pair -> {
        let (hex, repr) = pair;
        let actual = Bytes.float64be(0, hexBytes(hex));
        match repr {
            case "nan"  => Assert.assertTrueWithMsg(Float64.isNan(actual), "${hex} should be NaN")
            case "inf"  => Assert.assertEqWithMsg(expected = Float64.positiveInfinity(), actual, hex)
            case "-inf" => Assert.assertEqWithMsg(expected = Float64.negativeInfinity(), actual, hex)
            case _      => match Float64.fromString(repr) {
                case Some(expected) =>
                    Assert.assertEqWithMsg(expected = Float64.toString(expected), Float64.toString(actual),
                        "${hex}: expected ${repr}, got ${actual}")
                case None => Assert.fail("cannot parse vector ${repr}")
            }
        }
    }, Fixtures.floatVectors())

@Test
def bytesSliceStr(): Unit \ Assert =
    let v = hexBytes("00" + "53514c69746520666f726d6174203300");
    Assert.assertEq(expected = "SQLite format 3", Bytes.sliceStr(1, 15, v));
    Assert.assertEq(expected = Vector#{0i8, 83i8}, Bytes.slice(0, 2, v))

@Test
def bytesSignedWidths(): Unit \ Assert =
    Assert.assertEq(expected = -1i64, Bytes.i16be(0, hexBytes("ffff")));
    Assert.assertEq(expected = 32767i64, Bytes.i16be(0, hexBytes("7fff")));
    Assert.assertEq(expected = -32768i64, Bytes.i16be(0, hexBytes("8000")));
    Assert.assertEq(expected = -129i64, Bytes.i16be(0, hexBytes("ff7f")));
    Assert.assertEq(expected = 8388607i64, Bytes.i24be(0, hexBytes("7fffff")));
    Assert.assertEq(expected = -8388608i64, Bytes.i24be(0, hexBytes("800000")));
    Assert.assertEq(expected = 65536i64, Bytes.i24be(0, hexBytes("010000")));
    Assert.assertEq(expected = 140737488355327i64, Bytes.i48be(0, hexBytes("7fffffffffff")));
    Assert.assertEq(expected = -140737488355328i64, Bytes.i48be(0, hexBytes("800000000000")));
    Assert.assertEq(expected = -2i64, Bytes.i48be(1, hexBytes("00fffffffffffe")))
