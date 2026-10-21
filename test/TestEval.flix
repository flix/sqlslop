use SqlSlop.Eval
use SqlSlop.Fail
use SqlSlop.Value.Value

def ev_i(x: Int64): Value = Value.Integer(x)
def ev_r(x: Float64): Value = Value.Real(x)
def ev_t(x: String): Value = Value.Text(x)

@Test
def evalCompareStorageClasses(): Unit \ Assert =
    Assert.assertEq(expected = Comparison.LessThan, Eval.compare(Value.Null, ev_i(0i64)));
    Assert.assertEq(expected = Comparison.LessThan, Eval.compare(ev_i(5i64), ev_t("")));
    Assert.assertEq(expected = Comparison.LessThan, Eval.compare(ev_t("zzz"), Value.Blob(Vector#{})));
    Assert.assertEq(expected = Comparison.EqualTo, Eval.compare(ev_i(2i64), ev_r(2.0f64)));
    Assert.assertEq(expected = Comparison.LessThan, Eval.compare(ev_i(2i64), ev_r(2.5f64)));
    Assert.assertEq(expected = Comparison.GreaterThan, Eval.compare(ev_r(2.5f64), ev_i(2i64)));
    Assert.assertEq(expected = Comparison.LessThan, Eval.compare(ev_t("a"), ev_t("b")));
    Assert.assertEq(expected = Comparison.LessThan, Eval.compare(Value.Blob(Vector#{1i8}), Value.Blob(Vector#{-1i8})));
    Assert.assertEq(expected = Comparison.LessThan, Eval.compare(Value.Blob(Vector#{1i8}), Value.Blob(Vector#{1i8, 0i8})))

@Test
def evalCompareLargeIntegersWithReals(): Unit \ Assert =
    // 2^53 + 1 is not representable as a double; it must still compare greater than 2^53.
    Assert.assertEq(expected = Comparison.GreaterThan, Eval.compare(ev_i(9007199254740993i64), ev_r(9007199254740992.0f64)));
    Assert.assertEq(expected = Comparison.LessThan, Eval.compare(ev_i(9223372036854775807i64), ev_r(9223372036854775808.0f64)));
    Assert.assertEq(expected = Comparison.GreaterThan, Eval.compare(ev_i(-9223372036854775808i64), ev_r(-1.0e19f64)))

@Test
def evalTruth(): Unit \ Assert =
    Assert.assertEq(expected = None, Eval.truth(Value.Null));
    Assert.assertEq(expected = Some(true), Eval.truth(ev_i(-1i64)));
    Assert.assertEq(expected = Some(false), Eval.truth(ev_r(0.0f64)));
    Assert.assertEq(expected = Some(true), Eval.truth(ev_t("1")));
    Assert.assertEq(expected = Some(false), Eval.truth(ev_t("abc")));
    Assert.assertEq(expected = Some(true), Eval.truth(ev_t("0.5x")))

@Test
def evalNumericConversion(): Unit \ Assert =
    Assert.assertEq(expected = ev_i(12i64), Eval.toNumeric(ev_t("12abc")));
    Assert.assertEq(expected = ev_i(0i64), Eval.toNumeric(ev_t("abc")));
    Assert.assertEq(expected = ev_r(1.5f64), Eval.toNumeric(ev_t(" 1.5 ")));
    Assert.assertEq(expected = ev_r(-3.0e5f64), Eval.toNumeric(ev_t("-3e5")));
    Assert.assertEq(expected = ev_i(7i64), Eval.toNumeric(ev_t("7e")));
    Assert.assertEq(expected = ev_r(0.5f64), Eval.toNumeric(ev_t(".5")));
    Assert.assertEq(expected = ev_i(0i64), Eval.toNumeric(ev_t(".")));
    Assert.assertEq(expected = Value.Null, Eval.toNumeric(Value.Null));
    // affinity conversion only accepts whole numbers
    Assert.assertEq(expected = ev_i(12i64), Eval.applyNumericAffinity(ev_t("12")));
    Assert.assertEq(expected = ev_i(300000i64), Eval.applyNumericAffinity(ev_t("3.0e+5")));
    Assert.assertEq(expected = ev_r(1.5f64), Eval.applyNumericAffinity(ev_t("1.5")));
    Assert.assertEq(expected = ev_t("12abc"), Eval.applyNumericAffinity(ev_t("12abc")));
    Assert.assertEq(expected = ev_t("5"), Eval.applyAffinity(SqlSlop.Schema.Affinity.TextAffinity, ev_i(5i64)))

@Test
def evalArithmetic(): Unit \ Assert =
    Assert.assertEq(expected = ev_i(3i64), Eval.add(ev_i(1i64), ev_i(2i64)));
    Assert.assertEq(expected = ev_r(3.5f64), Eval.add(ev_i(1i64), ev_r(2.5f64)));
    Assert.assertEq(expected = Value.Null, Eval.add(ev_i(1i64), Value.Null));
    Assert.assertEq(expected = ev_r(9.223372036854775808e18f64), Eval.add(ev_i(9223372036854775807i64), ev_i(1i64)));
    Assert.assertEq(expected = ev_r(-9.223372036854775809e18f64), Eval.sub(ev_i(-9223372036854775808i64), ev_i(1i64)));
    Assert.assertEq(expected = ev_r(8.507059173023462e37f64), Eval.mul(ev_i(9223372036854775807i64), ev_i(9223372036854775807i64)));
    Assert.assertEq(expected = ev_i(-6i64), Eval.mul(ev_i(2i64), ev_i(-3i64)));
    Assert.assertEq(expected = ev_i(3i64), Eval.div(ev_i(7i64), ev_i(2i64)));
    Assert.assertEq(expected = ev_i(-3i64), Eval.div(ev_i(-7i64), ev_i(2i64)));
    Assert.assertEq(expected = ev_r(3.5f64), Eval.div(ev_i(7i64), ev_r(2.0f64)));
    Assert.assertEq(expected = Value.Null, Eval.div(ev_i(7i64), ev_i(0i64)));
    Assert.assertEq(expected = Value.Null, Eval.div(ev_r(7.0f64), ev_r(0.0f64)));
    Assert.assertEq(expected = ev_i(1i64), Eval.rem(ev_i(7i64), ev_i(3i64)));
    Assert.assertEq(expected = ev_i(-1i64), Eval.rem(ev_i(-7i64), ev_i(3i64)));
    Assert.assertEq(expected = ev_i(1i64), Eval.rem(ev_r(7.9f64), ev_r(3.2f64)));
    Assert.assertEq(expected = Value.Null, Eval.rem(ev_i(7i64), ev_i(0i64)));
    Assert.assertEq(expected = ev_i(7i64), Eval.add(ev_t("3"), ev_i(4i64)));
    Assert.assertEq(expected = ev_i(-5i64), Eval.negate(ev_t("5")));
    Assert.assertEq(expected = ev_t("ab"), Eval.concat(ev_t("a"), ev_t("b")));
    Assert.assertEq(expected = ev_t("1.5x"), Eval.concat(ev_r(1.5f64), ev_t("x")));
    Assert.assertEq(expected = Value.Null, Eval.concat(ev_t("a"), Value.Null))

@Test
def evalRealToText(): Unit \ Assert =
    Assert.assertEq(expected = "0.99", Eval.realToText(0.99f64));
    Assert.assertEq(expected = "1.0", Eval.realToText(1.0f64));
    Assert.assertEq(expected = "100.0", Eval.realToText(100.0f64));
    Assert.assertEq(expected = "-2.5", Eval.realToText(-2.5f64));
    Assert.assertEq(expected = "0.3", Eval.realToText(0.1f64 + 0.2f64));
    Assert.assertEq(expected = "0.333333333333333", Eval.realToText(1.0f64 / 3.0f64));
    Assert.assertEq(expected = "1.0e+300", Eval.realToText(1.0e300f64));
    Assert.assertEq(expected = "1.0e-05", Eval.realToText(1.0e-5f64));
    Assert.assertEq(expected = "0.0001", Eval.realToText(1.0e-4f64));
    Assert.assertEq(expected = "123456.789", Eval.realToText(123456.789f64));
    Assert.assertEq(expected = "1.0e+15", Eval.realToText(1.0e15f64));
    Assert.assertEq(expected = "2.5e+15", Eval.realToText(2.5e15f64));
    Assert.assertEq(expected = "123456789012345.0", Eval.realToText(123456789012345.0f64));
    Assert.assertEq(expected = "0.0", Eval.realToText(0.0f64));
    Assert.assertEq(expected = "0.0", Eval.realToText(-0.0f64));  // as SQLite does
    Assert.assertEq(expected = "9.99999999999999", Eval.realToText(9.99999999999999f64));
    Assert.assertEq(expected = "10.0", Eval.realToText(9.999999999999999f64))

@Test
def evalLike(): Unit \ Assert =
    Assert.assertTrue(Eval.like("%jobim%", "Antônio Carlos JOBIM", None));
    Assert.assertTrue(Eval.like("a_c%", "ABCDEF", None));
    Assert.assertFalse(Eval.like("a_c", "ABCD", None));
    Assert.assertTrue(Eval.like("", "", None));
    Assert.assertFalse(Eval.like("", "x", None));
    Assert.assertTrue(Eval.like("%", "", None));
    Assert.assertTrue(Eval.like("50\\%", "50%", Some('\\')));
    Assert.assertFalse(Eval.like("50\\%", "500", Some('\\')));
    Assert.assertFalse(Eval.like("É", "é", None));  // only ASCII folds
    Assert.assertTrue(Eval.like("%b%b%", "abcb", None))

@Test
def evalFunctions(): Unit \ Assert =
    let call = (name, args) -> Fail.toResult(() -> Eval.callFunction(name, args));
    Assert.assertEq(expected = Ok(ev_i(5i64)), call("length", ev_t("héllo") :: Nil));
    Assert.assertEq(expected = Ok(ev_i(3i64)), call("length", ev_i(123i64) :: Nil));
    Assert.assertEq(expected = Ok(ev_t("HéLLO")), call("upper", ev_t("héllo") :: Nil));
    Assert.assertEq(expected = Ok(ev_t("héllo")), call("lower", ev_t("HéLLO") :: Nil));
    Assert.assertEq(expected = Ok(ev_t("ell")), call("substr", ev_t("hello") :: ev_i(2i64) :: ev_i(3i64) :: Nil));
    Assert.assertEq(expected = Ok(ev_t("lo")), call("substr", ev_t("hello") :: ev_i(-2i64) :: Nil));
    Assert.assertEq(expected = Ok(ev_t("he")), call("substr", ev_t("hello") :: ev_i(3i64) :: ev_i(-2i64) :: Nil));
    Assert.assertEq(expected = Ok(ev_t("h")), call("substr", ev_t("hello") :: ev_i(0i64) :: ev_i(2i64) :: Nil));
    Assert.assertEq(expected = Ok(ev_i(3i64)), call("instr", ev_t("hello") :: ev_t("l") :: Nil));
    Assert.assertEq(expected = Ok(ev_i(0i64)), call("instr", ev_t("hello") :: ev_t("z") :: Nil));
    Assert.assertEq(expected = Ok(ev_r(1.0f64)), call("round", ev_r(0.99f64) :: ev_i(1i64) :: Nil));
    Assert.assertEq(expected = Ok(ev_r(3.0f64)), call("round", ev_r(2.5f64) :: Nil));
    Assert.assertEq(expected = Ok(ev_r(-3.0f64)), call("round", ev_r(-2.5f64) :: Nil));
    Assert.assertEq(expected = Ok(ev_r(3.14f64)), call("round", ev_r(3.14159f64) :: ev_i(2i64) :: Nil));
    Assert.assertEq(expected = Ok(ev_t("3132")), call("hex", ev_i(12i64) :: Nil));
    Assert.assertEq(expected = Ok(ev_t("00FF")), call("hex", Value.Blob(Vector#{0i8, -1i8}) :: Nil));
    Assert.assertEq(expected = Ok(ev_t("b")), call("coalesce", Value.Null :: ev_t("b") :: ev_t("c") :: Nil));
    Assert.assertEq(expected = Ok(Value.Null), call("nullif", ev_i(1i64) :: ev_i(1i64) :: Nil));
    Assert.assertEq(expected = Ok(ev_i(1i64)), call("min", ev_i(3i64) :: ev_i(1i64) :: ev_i(2i64) :: Nil));
    Assert.assertEq(expected = Ok(Value.Null), call("max", ev_i(3i64) :: Value.Null :: Nil));
    Assert.assertEq(expected = Ok(ev_t("h@llo")), call("replace", ev_t("hallo") :: ev_t("a") :: ev_t("@") :: Nil));
    Assert.assertEq(expected = Ok(ev_t("real")), call("typeof", ev_r(1.0f64) :: Nil));
    Assert.assertEq(expected = Ok(ev_t("'it''s'")), call("quote", ev_t("it's") :: Nil));
    Assert.assertTrue(Result.isErr(call("nosuch", Nil)));
    Assert.assertTrue(Result.isErr(call("length", Nil)))

@Test
def evalCast(): Unit \ Assert =
    use SqlSlop.Schema.Affinity;
    Assert.assertEq(expected = ev_i(12i64), Eval.cast(Affinity.IntegerAffinity, ev_t("12abc")));
    Assert.assertEq(expected = ev_i(3i64), Eval.cast(Affinity.IntegerAffinity, ev_r(3.7f64)));
    Assert.assertEq(expected = ev_i(-3i64), Eval.cast(Affinity.IntegerAffinity, ev_r(-3.7f64)));
    Assert.assertEq(expected = ev_r(5.0f64), Eval.cast(Affinity.RealAffinity, ev_i(5i64)));
    Assert.assertEq(expected = ev_t("0.99"), Eval.cast(Affinity.TextAffinity, ev_r(0.99f64)));
    Assert.assertEq(expected = Value.Blob(Vector#{97i8}), Eval.cast(Affinity.BlobAffinity, ev_t("a")));
    Assert.assertEq(expected = ev_i(300000i64), Eval.cast(Affinity.NumericAffinity, ev_t("3.0e+5")));
    Assert.assertEq(expected = ev_r(1.5f64), Eval.cast(Affinity.NumericAffinity, ev_t("1.5")));
    Assert.assertEq(expected = Value.Null, Eval.cast(Affinity.IntegerAffinity, Value.Null))
