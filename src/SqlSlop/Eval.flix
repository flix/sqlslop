///
/// SQLite value semantics: comparison across storage classes, three-valued
/// logic, numeric conversion of text, affinity, arithmetic, LIKE, and the
/// scalar functions.
///
pub mod SqlSlop.Eval {

    use SqlSlop.Bytes
    use SqlSlop.Fail
    use SqlSlop.Fail.Fail
    use SqlSlop.Schema.Affinity
    use SqlSlop.SqlError.SqlError
    use SqlSlop.Value.Value

    // ---- collations ----------------------------------------------------

    ///
    /// The built-in collating sequences.
    ///
    pub enum Collation with Eq, Order, ToString {
        case Binary
        case NoCase
        case RTrim
    }

    pub def collationFromName(name: String): Option[Collation] = match String.toUpperCase(name) {
        case "BINARY" => Some(Collation.Binary)
        case "NOCASE" => Some(Collation.NoCase)
        case "RTRIM"  => Some(Collation.RTrim)
        case _        => None
    }

    ///
    /// The text as the collation sees it: case-folded (ASCII) for NOCASE,
    /// trailing spaces removed for RTRIM.
    ///
    pub def collationKey(c: Collation, s: String): String = match c {
        case Collation.Binary => s
        case Collation.NoCase => String.map(foldCase, s)
        case Collation.RTrim  => String.dropWhileRight(ch -> ch == ' ', s)
    }

    ///
    /// Compares under a collation: only text is affected.
    ///
    pub def compareWith(c: Collation, a: Value, b: Value): Comparison = match (c, a, b) {
        case (Collation.Binary, _, _) => compare(a, b)
        case (_, Value.Text(x), Value.Text(y)) => Order.compare(collationKey(c, x), collationKey(c, y))
        case _ => compare(a, b)
    }

    ///
    /// Normalises a value for grouping under a collation.
    ///
    pub def normalizeKeyWith(c: Collation, v: Value): Value = match (c, v) {
        case (Collation.Binary, _) => normalizeKey(v)
        case (_, Value.Text(s))    => Value.Text(collationKey(c, s))
        case _                     => normalizeKey(v)
    }

    // ---- comparison ----------------------------------------------------

    ///
    /// Total order used by ORDER BY and by the comparison operators:
    /// NULL < INTEGER and REAL (compared numerically) < TEXT < BLOB.
    ///
    pub def compare(a: Value, b: Value): Comparison = match (a, b) {
        case (Value.Null, Value.Null)             => Comparison.EqualTo
        case (Value.Null, _)                      => Comparison.LessThan
        case (_, Value.Null)                      => Comparison.GreaterThan
        case (Value.Integer(x), Value.Integer(y)) => Order.compare(x, y)
        case (Value.Real(x), Value.Real(y))       => compareReals(x, y)
        case (Value.Integer(x), Value.Real(y))    => compareIntReal(x, y)
        case (Value.Real(x), Value.Integer(y))    => flip(compareIntReal(y, x))
        case (Value.Integer(_), _)                => Comparison.LessThan
        case (Value.Real(_), _)                   => Comparison.LessThan
        case (_, Value.Integer(_))                => Comparison.GreaterThan
        case (_, Value.Real(_))                   => Comparison.GreaterThan
        case (Value.Text(x), Value.Text(y))       => Order.compare(x, y)
        case (Value.Text(_), Value.Blob(_))       => Comparison.LessThan
        case (Value.Blob(_), Value.Text(_))       => Comparison.GreaterThan
        case (Value.Blob(x), Value.Blob(y))       => compareBlobs(x, y)
    }

    ///
    /// IEEE comparison, so that -0.0 equals 0.0 (Flix's `==` and `Order`
    /// on Float64 distinguish them).
    ///
    def compareReals(x: Float64, y: Float64): Comparison =
        if (x < y) Comparison.LessThan else if (x > y) Comparison.GreaterThan else Comparison.EqualTo

    ///
    /// Reverses a comparison.
    ///
    pub def flip(c: Comparison): Comparison = match c {
        case Comparison.LessThan    => Comparison.GreaterThan
        case Comparison.GreaterThan => Comparison.LessThan
        case Comparison.EqualTo     => Comparison.EqualTo
    }

    ///
    /// Compares an integer with a real exactly, even beyond 2^53.
    ///
    def compareIntReal(i: Int64, r: Float64): Comparison =
        if (r >= 9223372036854775808.0f64) Comparison.LessThan
        else if (r < -9223372036854775808.0f64) Comparison.GreaterThan
        else {
            let f = Int64.toFloat64(i);
            if (f < r) Comparison.LessThan
            else if (f > r) Comparison.GreaterThan
            else {
                // Equal as doubles: compare against the truncated real and its fraction.
                let ri = Float64.clampToInt64(min = Int64.minValue(), max = Int64.maxValue(), nanValue = 0i64, r);
                if (i < ri) Comparison.LessThan
                else if (i > ri) Comparison.GreaterThan
                else {
                    let frac = r - Int64.toFloat64(ri);
                    if (frac > 0.0f64) Comparison.LessThan
                    else if (frac < 0.0f64) Comparison.GreaterThan
                    else Comparison.EqualTo
                }
            }
        }

    def compareBlobs(x: Vector[Int8], y: Vector[Int8]): Comparison =
        let n = Int32.min(Vector.length(x), Vector.length(y));
        def loop(i) = {
            if (i >= n) Order.compare(Vector.length(x), Vector.length(y))
            else {
                let c = Order.compare(Bytes.u8(i, x), Bytes.u8(i, y));
                if (c == Comparison.EqualTo) loop(i + 1) else c
            }
        };
        loop(0)

    // ---- truth ---------------------------------------------------------

    ///
    /// Interprets a value as a boolean: NULL is unknown, numbers are true
    /// when non-zero, text and blobs are converted to a number first.
    ///
    pub def truth(v: Value): Option[Bool] = match v {
        case Value.Null       => None
        case Value.Integer(i) => Some(i != 0i64)
        case Value.Real(r)    => Some(r != 0.0f64)
        case _                => truth(toNumeric(v))
    }

    pub def ofBool(b: Bool): Value = Value.Integer(if (b) 1i64 else 0i64)

    pub def ofTruth(t: Option[Bool]): Value = match t {
        case Some(b) => ofBool(b)
        case None    => Value.Null
    }

    // ---- conversions ---------------------------------------------------

    ///
    /// Converts for arithmetic: text and blobs become the number their
    /// longest numeric prefix denotes, or 0; NULL stays NULL.
    ///
    pub def toNumeric(v: Value): Value = match v {
        case Value.Null       => Value.Null
        case Value.Integer(_) => v
        case Value.Real(_)    => v
        case Value.Text(s)    => Option.getWithDefault(Value.Integer(0i64), numericPrefix(s))
        case Value.Blob(b)    => Option.getWithDefault(Value.Integer(0i64), numericPrefix(String.fromBytes(b)))
    }

    ///
    /// Applies NUMERIC affinity: text that is entirely a well-formed number
    /// becomes that number (an integer when it is integral); anything else
    /// is unchanged.
    ///
    pub def applyNumericAffinity(v: Value): Value = match v {
        case Value.Text(s) => match wholeNumber(s) {
            case Some(n) => integralToInteger(n)
            case None    => v
        }
        case Value.Real(r) => integralToInteger(Value.Real(r))
        case _ => v
    }

    ///
    /// Applies INTEGER or REAL affinity for comparisons: same as NUMERIC.
    ///
    pub def applyAffinity(aff: Affinity, v: Value): Value = match aff {
        case Affinity.IntegerAffinity => applyNumericAffinity(v)
        case Affinity.RealAffinity    => applyNumericAffinity(v)
        case Affinity.NumericAffinity => applyNumericAffinity(v)
        case Affinity.TextAffinity    => match v {
            case Value.Integer(_) => Value.Text(Option.getWithDefault("", toText(v)))
            case Value.Real(_)    => Value.Text(Option.getWithDefault("", toText(v)))
            case _                => v
        }
        case Affinity.BlobAffinity    => v
    }

    ///
    /// A real with an integral value that fits in 64 bits becomes an integer.
    ///
    def integralToInteger(v: Value): Value = match v {
        case Value.Real(r) =>
            if (r == Float64.floor(r) and r > -9223372036854775808.0f64 and r < 9223372036854775808.0f64)
                Value.Integer(Float64.clampToInt64(min = Int64.minValue(), max = Int64.maxValue(), nanValue = 0i64, r))
            else v
        case _ => v
    }

    ///
    /// Normalises a value for use as a GROUP BY / DISTINCT key under the
    /// comparison rules: integral reals (including -0.0) become integers.
    ///
    pub def normalizeKey(v: Value): Value = match v {
        case Value.Real(_) => integralToInteger(v)
        case _             => v
    }

    ///
    /// The text of a value; NULL has none. Blobs are read as UTF-8.
    ///
    pub def toText(v: Value): Option[String] = match v {
        case Value.Null       => None
        case Value.Integer(i) => Some("${i}")
        case Value.Real(r)    => Some(realToText(r))
        case Value.Text(s)    => Some(s)
        case Value.Blob(b)    => Some(String.fromBytes(b))
    }

    ///
    /// Renders a real the way SQLite does (`%!.15g`): at most 15 significant
    /// digits, always a decimal point, exponent form outside 1e-4..1e15.
    ///
    pub def realToText(r: Float64): String = realToTextDigits(r, 15)

    ///
    /// Renders a real with at most `digits` significant digits (`%!.Ng`).
    ///
    pub def realToTextDigits(r: Float64, digits: Int32): String =
        if (Float64.isNan(r)) "null"
        else if (r == Float64.positiveInfinity()) "Inf"
        else if (r == Float64.negativeInfinity()) "-Inf"
        else if (r >= 0.0f64 and r <= 0.0f64) "0.0"  // SQLite prints -0.0 as 0.0
        else {
            let (negative, ds, exp10) = decimalDigits(Float64.abs(r));
            let (d15, e15) = roundDigits(ds, exp10, digits);
            let sign = if (negative or r < 0.0f64) "-" else "";
            // e15 is the exponent of the first digit: value = 0.d15 * 10^e15 => leading digit exponent e15 - 1
            let lead = e15 - 1;
            if (lead < -4 or lead >= 15) {
                let mant = if (String.length(d15) == 1) "${d15}.0" else "${String.takeLeft(1, d15)}.${String.dropLeft(1, d15)}";
                let esign = if (lead < 0) "-" else "+";
                let eabs = Int32.abs(lead);
                let edigits = if (eabs < 10) "0${eabs}" else "${eabs}";
                "${sign}${mant}e${esign}${edigits}"
            } else if (lead < 0) {
                "${sign}0.${String.repeat(-lead - 1, "0")}${d15}"
            } else {
                let intLen = lead + 1;
                let n = String.length(d15);
                if (n <= intLen) "${sign}${d15}${String.repeat(intLen - n, "0")}.0"
                else "${sign}${String.takeLeft(intLen, d15)}.${String.dropLeft(intLen, d15)}"
            }
        }

    ///
    /// The shortest decimal digits of a positive finite real, without
    /// trailing zeros, and the exponent such that value = 0.digits * 10^exp.
    ///
    def decimalDigits(x: Float64): (Bool, String, Int32) =
        let s = Float64.toString(x);
        let (mantissa, exp) = match String.indexOf(substr = "E", s) {
            case Some(k) => (String.takeLeft(k, s), Option.getWithDefault(0, Int32.fromString(String.dropLeft(k + 1, s))))
            case None    => (s, 0)
        };
        let (intPart, fracPart) = match String.indexOf(substr = ".", mantissa) {
            case Some(k) => (String.takeLeft(k, mantissa), String.dropLeft(k + 1, mantissa))
            case None    => (mantissa, "")
        };
        let raw = intPart + fracPart;
        let stripped = String.dropWhileLeft(c -> c == '0', raw);
        let leadingZeros = String.length(raw) - String.length(stripped);
        let digits = String.dropWhileRight(c -> c == '0', stripped);
        let e = String.length(intPart) + exp - leadingZeros;
        (false, if (String.isEmpty(digits)) "0" else digits, e)

    ///
    /// Rounds a digit string (half up) to `n` significant digits, dropping
    /// trailing zeros; may bump the exponent on carry.
    ///
    def roundDigits(digits: String, exp10: Int32, n: Int32): (String, Int32) =
        if (String.length(digits) <= n) (digits, exp10)
        else {
            let keep = String.takeLeft(n, digits);
            let next = String.charAt(n, digits);
            if (next < '5') (String.dropWhileRight(c -> c == '0', keep), exp10)
            else {
                // increment the kept digits
                def inc(cs, acc) = match cs {
                    case Nil => ('1' :: acc, true)
                    case c :: rest =>
                        if (c == '9') inc(rest, '0' :: acc)
                        else {
                            let d = Option.getWithDefault(0, Char.getNumericValue(c)) + 1;
                            let c1 = Option.getWithDefault('9', Char.forDigit(radix = 10, d));
                            (List.reverse(rest) `List.append` (c1 :: Nil) `List.append` acc, false)
                        }
                };
                let (chars, carried) = inc(List.reverse(String.toList(keep)), Nil);
                let rounded = List.foldLeft((acc, c) -> acc + Char.toString(c), "", chars);
                let trimmed = String.dropWhileRight(c -> c == '0', rounded);
                (if (String.isEmpty(trimmed)) "1" else trimmed, if (carried) exp10 + 1 else exp10)
            }
        }

    ///
    /// The longest prefix of `s` (after leading whitespace) that is a
    /// number, as a value; `None` if there is none.
    ///
    pub def numericPrefix(s: String): Option[Value] = match numberSpan(s) {
        case None => None
        case Some((start, end, isInt)) => parseNumber(String.slice(start = start, end = end, s), isInt)
    }

    ///
    /// The number `s` denotes if all of `s` (modulo surrounding whitespace) is one.
    ///
    pub def wholeNumber(s: String): Option[Value] = match numberSpan(s) {
        case None => None
        case Some((start, end, isInt)) =>
            if (String.isEmpty(String.trim(String.dropLeft(end, s)))) parseNumber(String.slice(start = start, end = end, s), isInt)
            else None
    }

    def parseNumber(text: String, isInt: Bool): Option[Value] =
        if (isInt) match Int64.fromString(text) {
            case Some(i) => Some(Value.Integer(i))
            case None    => Option.map(r -> Value.Real(r), Float64.fromString(text))
        } else Option.map(r -> Value.Real(r), Float64.fromString(text))

    ///
    /// `(start, end, isInteger)` of the numeric prefix: optional sign, digits,
    /// optional fraction, optional exponent. Requires at least one digit.
    ///
    def numberSpan(s: String): Option[(Int32, Int32, Bool)] =
        let n = String.length(s);
        let at = i -> String.charAt(i, s);
        def digits(i) = if (i < n and Char.isAsciiDigit(at(i))) digits(i + 1) else i;
        let start = {
            def ws(i) = if (i < n and Char.isWhitespace(at(i))) ws(i + 1) else i;
            ws(0)
        };
        let afterSign = if (start < n and (at(start) == '-' or at(start) == '+')) start + 1 else start;
        let intEnd = digits(afterSign);
        let (fracEnd, hasFrac) =
            if (intEnd < n and at(intEnd) == '.') { let e = digits(intEnd + 1); (e, true) } else (intEnd, false);
        let hasDigits = intEnd > afterSign or (hasFrac and fracEnd > intEnd + 1);
        if (not hasDigits) None
        else {
            let (expEnd, hasExp) =
                if (fracEnd < n and (at(fracEnd) == 'e' or at(fracEnd) == 'E')) {
                    let es = if (fracEnd + 1 < n and (at(fracEnd + 1) == '-' or at(fracEnd + 1) == '+')) fracEnd + 2 else fracEnd + 1;
                    let e = digits(es);
                    if (e > es) (e, true) else (fracEnd, false)
                } else (fracEnd, false);
            Some((start, expEnd, not hasFrac and not hasExp))
        }

    // ---- arithmetic ----------------------------------------------------

    pub def negate(v: Value): Value = match toNumeric(v) {
        case Value.Integer(i) => if (i == Int64.minValue()) Value.Real(-(Int64.toFloat64(i))) else Value.Integer(-i)
        case Value.Real(r)    => Value.Real(-r)
        case other            => other
    }

    pub def add(a: Value, b: Value): Value = numericOp(a, b, (x, y) -> {
        let r = x + y;
        // overflow when both operands have the sign that the result lacks
        if (Int64.bitwiseAnd(Int64.bitwiseXor(x, r), Int64.bitwiseXor(y, r)) < 0i64) Value.Real(Int64.toFloat64(x) + Int64.toFloat64(y))
        else Value.Integer(r)
    }, (x, y) -> x + y)

    pub def sub(a: Value, b: Value): Value = numericOp(a, b, (x, y) -> {
        let r = x - y;
        if (Int64.bitwiseAnd(Int64.bitwiseXor(x, y), Int64.bitwiseXor(x, r)) < 0i64) Value.Real(Int64.toFloat64(x) - Int64.toFloat64(y))
        else Value.Integer(r)
    }, (x, y) -> x - y)

    pub def mul(a: Value, b: Value): Value = numericOp(a, b, (x, y) -> {
        if (x == 0i64 or y == 0i64) Value.Integer(0i64)
        else {
            let r = x * y;
            let overflow = (x == -1i64 and y == Int64.minValue()) or (y == -1i64 and x == Int64.minValue()) or r / y != x;
            if (overflow) Value.Real(Int64.toFloat64(x) * Int64.toFloat64(y)) else Value.Integer(r)
        }
    }, (x, y) -> x * y)

    pub def div(a: Value, b: Value): Value = match (toNumeric(a), toNumeric(b)) {
        case (Value.Integer(x), Value.Integer(y)) =>
            if (y == 0i64) Value.Null
            else if (y == -1i64 and x == Int64.minValue()) Value.Real(-(Int64.toFloat64(x)))
            else Value.Integer(x / y)
        case (x, y) => match (asReal(x), asReal(y)) {
            case (Some(p), Some(q)) => if (q == 0.0f64) Value.Null else Value.Real(p / q)
            case _ => Value.Null
        }
    }

    ///
    /// `%` casts both operands to INTEGER first, as SQLite does.
    ///
    pub def rem(a: Value, b: Value): Value = match (castToInteger(a), castToInteger(b)) {
        case (Value.Integer(x), Value.Integer(y)) =>
            if (y == 0i64) Value.Null else if (y == -1i64) Value.Integer(0i64) else Value.Integer(Int64.remainder(x, y))
        case _ => Value.Null
    }

    def numericOp(a: Value, b: Value, ints: (Int64, Int64) -> Value, reals: (Float64, Float64) -> Float64): Value =
        match (toNumeric(a), toNumeric(b)) {
            case (Value.Integer(x), Value.Integer(y)) => ints(x, y)
            case (x, y) => match (asReal(x), asReal(y)) {
                case (Some(p), Some(q)) => Value.Real(reals(p, q))
                case _ => Value.Null
            }
        }

    def asReal(v: Value): Option[Float64] = match v {
        case Value.Integer(i) => Some(Int64.toFloat64(i))
        case Value.Real(r)    => Some(r)
        case _                => None
    }

    pub def concat(a: Value, b: Value): Value = match (toText(a), toText(b)) {
        case (Some(x), Some(y)) => Value.Text(x + y)
        case _                  => Value.Null
    }

    // ---- CAST ----------------------------------------------------------

    ///
    /// `CAST(v AS type)` for the affinity of `type`.
    ///
    pub def cast(aff: Affinity, v: Value): Value = match v {
        case Value.Null => Value.Null
        case _ => match aff {
            case Affinity.IntegerAffinity => castToInteger(v)
            case Affinity.RealAffinity    => match toNumeric(v) {
                case Value.Integer(i) => Value.Real(Int64.toFloat64(i))
                case other            => other
            }
            case Affinity.TextAffinity    => Value.Text(Option.getWithDefault("", toText(v)))
            case Affinity.BlobAffinity    => match v {
                case Value.Blob(_) => v
                case _             => Value.Blob(String.toBytes(Option.getWithDefault("", toText(v))))
            }
            case Affinity.NumericAffinity => integralToInteger(toNumeric(v))
        }
    }

    ///
    /// The integer a LIMIT/OFFSET expression denotes, if it is one.
    ///
    pub def castInt(v: Value): Option[Int64] = match castToInteger(v) {
        case Value.Integer(i) => Some(i)
        case _                => None
    }

    def castToInteger(v: Value): Value = match toNumeric(v) {
        case Value.Real(r) =>
            if (Float64.isNan(r)) Value.Integer(0i64)
            else Value.Integer(Float64.clampToInt64(min = Int64.minValue(), max = Int64.maxValue(), nanValue = 0i64, r))
        case other => other
    }

    // ---- LIKE ----------------------------------------------------------

    ///
    /// `subject LIKE pattern [ESCAPE esc]`: `%` matches any sequence, `_` one
    /// character; ASCII letters compare case-insensitively.
    ///
    pub def like(pattern: String, subject: String, esc: Option[Char]): Bool =
        let p = String.toVector(pattern);
        let s = String.toVector(subject);
        let pn = Vector.length(p);
        let sn = Vector.length(s);
        let same = (a, b) -> foldCase(a) == foldCase(b);
        def go(pi, si) = {
            if (pi >= pn) si >= sn
            else {
                let pc = Vector.get(pi, p);
                if (Some(pc) == esc) {
                    pi + 1 < pn and si < sn and same(Vector.get(pi + 1, p), Vector.get(si, s)) and go(pi + 2, si + 1)
                }
                else if (pc == '%') {
                    // try every suffix of the subject
                    def star(k) = if (k > sn) false else if (go(pi + 1, k)) true else star(k + 1);
                    star(si)
                }
                else if (pc == '_') si < sn and go(pi + 1, si + 1)
                else si < sn and same(pc, Vector.get(si, s)) and go(pi + 1, si + 1)
            }
        };
        go(0, 0)

    ///
    /// `subject GLOB pattern`: `*` any sequence, `?` one character, `[…]` a
    /// set with ranges and `^`/`!` negation; case-sensitive.
    ///
    pub def glob(pattern: String, subject: String): Bool =
        let p = String.toVector(pattern);
        let s = String.toVector(subject);
        let pn = Vector.length(p);
        let sn = Vector.length(s);
        // does the class starting after '[' at pi match c? returns (matched, index after ']')
        def classMatch(pi, c) = {
            let (negate, start) = if (pi < pn and (Vector.get(pi, p) == '^' or Vector.get(pi, p) == '!')) (true, pi + 1) else (false, pi);
            def scan(i, firstItem, found) = {
                if (i >= pn) (false, pn)
                else {
                    let pc = Vector.get(i, p);
                    if (pc == ']' and not firstItem) (found != negate, i + 1)
                    else if (i + 2 < pn and Vector.get(i + 1, p) == '-' and Vector.get(i + 2, p) != ']')
                        scan(i + 3, false, found or (c >= pc and c <= Vector.get(i + 2, p)))
                    else scan(i + 1, false, found or c == pc)
                }
            };
            scan(start, true, false)
        };
        def go(pi, si) = {
            if (pi >= pn) si >= sn
            else {
                let pc = Vector.get(pi, p);
                if (pc == '*') {
                    def star(k) = if (k > sn) false else if (go(pi + 1, k)) true else star(k + 1);
                    star(si)
                }
                else if (pc == '?') si < sn and go(pi + 1, si + 1)
                else if (pc == '[') {
                    if (si >= sn) false
                    else {
                        let (ok, next) = classMatch(pi + 1, Vector.get(si, s));
                        ok and go(next, si + 1)
                    }
                }
                else si < sn and pc == Vector.get(si, s) and go(pi + 1, si + 1)
            }
        };
        go(0, 0)

    def foldCase(c: Char): Char = match String.indexOf(substr = Char.toString(c), upperAscii()) {
        case Some(i) if c >= 'A' and c <= 'Z' => String.charAt(i, lowerAscii())
        case _ => c
    }

    def raiseCase(c: Char): Char = match String.indexOf(substr = Char.toString(c), lowerAscii()) {
        case Some(i) if c >= 'a' and c <= 'z' => String.charAt(i, upperAscii())
        case _ => c
    }

    def upperAscii(): String = "ABCDEFGHIJKLMNOPQRSTUVWXYZ"

    def lowerAscii(): String = "abcdefghijklmnopqrstuvwxyz"

    // ---- scalar functions ----------------------------------------------

    ///
    /// Evaluates the scalar function `name` (lower case) on `args`.
    ///
    pub def callFunction(name: String, args: List[Value]): Value \ Fail = match (name, args) {
        case ("length", v :: Nil) => match v {
            case Value.Null    => Value.Null
            case Value.Blob(b) => Value.Integer(Int32.toInt64(Vector.length(b)))
            case _             => Value.Integer(Int32.toInt64(String.length(Option.getWithDefault("", toText(v)))))
        }
        case ("upper", v :: Nil) => mapText(s -> String.map(raiseCase, s), v)
        case ("lower", v :: Nil) => mapText(s -> String.map(foldCase, s), v)
        case ("abs", v :: Nil) => match toNumeric(v) {
            case Value.Integer(i) => if (i == Int64.minValue()) Fail.fail(SqlError.Runtime("integer overflow in abs()")) else Value.Integer(Int64.abs(i))
            case Value.Real(r)    => Value.Real(Float64.abs(r))
            case other            => other
        }
        case ("typeof", v :: Nil) => Value.Text(SqlSlop.Value.typeName(v))
        case ("coalesce", _) => coalesce(args)
        case ("ifnull", _ :: _ :: Nil) => coalesce(args)
        case ("nullif", a :: b :: Nil) => if (compare(a, b) == Comparison.EqualTo) Value.Null else a
        case ("substr", s :: start :: Nil) => substr(s, start, None)
        case ("substr", s :: start :: len :: Nil) => substr(s, start, Some(len))
        case ("substring", s :: start :: Nil) => substr(s, start, None)
        case ("substring", s :: start :: len :: Nil) => substr(s, start, Some(len))
        case ("instr", Value.Blob(hay) :: Value.Blob(needle) :: Nil) => Value.Integer(Int32.toInt64(blobIndexOf(needle, hay) + 1))
        case ("instr", a :: b :: Nil) => match (toText(a), toText(b)) {
            case (Some(x), Some(y)) => Value.Integer(Int32.toInt64(Option.getWithDefault(-1, String.indexOf(substr = y, x)) + 1))
            case _ => Value.Null
        }
        case ("trim", v :: Nil) => mapText(String.trim, v)
        case ("ltrim", v :: Nil) => mapText(String.trimLeft, v)
        case ("rtrim", v :: Nil) => mapText(String.trimRight, v)
        case ("trim", v :: cs :: Nil) => trimChars(v, cs, true, true)
        case ("ltrim", v :: cs :: Nil) => trimChars(v, cs, true, false)
        case ("rtrim", v :: cs :: Nil) => trimChars(v, cs, false, true)
        case ("round", v :: Nil) => round(v, Value.Integer(0i64))
        case ("round", v :: n :: Nil) => round(v, n)
        case ("hex", v :: Nil) => match v {
            case Value.Null    => Value.Text("")
            case Value.Blob(b) => Value.Text(String.toUpperCase(Util.Codec.encodeHex(b)))
            case _             => Value.Text(String.toUpperCase(Util.Codec.encodeHex(String.toBytes(Option.getWithDefault("", toText(v))))))
        }
        case ("replace", s :: needle :: repl :: Nil) => match (toText(s), toText(needle), toText(repl)) {
            case (Some(x), Some(f), Some(t)) => if (String.isEmpty(f)) Value.Text(x) else Value.Text(String.replace(src = f, dst = t, x))
            case _ => Value.Null
        }
        case ("min", _ :: _ :: _) => extremum(args, Comparison.LessThan)
        case ("max", _ :: _ :: _) => extremum(args, Comparison.GreaterThan)
        case ("quote", v :: Nil) => Value.Text(SqlSlop.Value.show(v))
        case ("iif", c :: a :: b :: Nil) => if (truth(c) == Some(true)) a else b
        case ("sign", v :: Nil) => match v {
            case Value.Integer(i) => Value.Integer(if (i > 0i64) 1i64 else if (i < 0i64) -1i64 else 0i64)
            case Value.Real(r)    => Value.Integer(if (r > 0.0f64) 1i64 else if (r < 0.0f64) -1i64 else 0i64)
            case _                => Value.Null
        }
        case ("unicode", v :: Nil) => match toText(v) {
            case Some(t) if not String.isEmpty(t) => Value.Integer(Int32.toInt64(Char.toBmpCodePoint(String.charAt(0, t))))
            case _ => Value.Null
        }
        case ("char", _) => Value.Text(List.foldLeft((acc, v) -> match v {
            case Value.Integer(i) => acc + CodePoint.toString(Int64.clampToInt32(min = 0, max = 1114111, i))
            case _ => acc
        }, "", args))
        case ("printf", fmt :: rest) => printf(fmt, rest)
        case ("format", fmt :: rest) => printf(fmt, rest)
        case ("date", v :: mods) => dateFn(v, mods, dt -> Value.Text(SqlSlop.DateTime.dateString(dt)))
        case ("time", v :: mods) => dateFn(v, mods, dt -> Value.Text(SqlSlop.DateTime.timeString(dt)))
        case ("datetime", v :: mods) => dateFn(v, mods, dt -> Value.Text(SqlSlop.DateTime.dateTimeString(dt)))
        case ("julianday", v :: mods) => dateFn(v, mods, dt -> Value.Real(SqlSlop.DateTime.julianDay(dt)))
        case ("unixepoch", v :: mods) => dateFn(v, mods, dt -> Value.Integer(SqlSlop.DateTime.unixEpoch(dt)))
        case ("strftime", f :: v :: mods) => match toText(f) {
            case None => Value.Null
            case Some(format) => dateFn(v, mods, dt -> match SqlSlop.DateTime.strftime(format, dt) {
                case Some(text) => Value.Text(text)
                case None       => Value.Null
            })
        }
        case ("sqlite_version", Nil) => Value.Text("3.0.0-sqlslop")
        case _ => Fail.fail(SqlError.Runtime("no such function: ${name}/${List.length(args)}"))
    }

    def blobIndexOf(needle: Vector[Int8], hay: Vector[Int8]): Int32 =
        let n = Vector.length(needle);
        let h = Vector.length(hay);
        def matches(i, j) = if (j >= n) true else if (Vector.get(i + j, hay) == Vector.get(j, needle)) matches(i, j + 1) else false;
        def go(i) = if (i + n > h) -1 else if (matches(i, 0)) i else go(i + 1);
        if (n == 0) 0 else go(0)

    def dateFn(v: Value, mods: List[Value], out: SqlSlop.DateTime.Dt -> Value): Value = match SqlSlop.DateTime.resolve(v, mods) {
        case Some(dt) => out(dt)
        case None     => Value.Null
    }

    ///
    /// `printf(format, args…)`: %d %i %s %f %x %X %% with `-`/`0` flags,
    /// width and precision. Missing arguments read as NULL.
    ///
    def printf(fmtV: Value, args: List[Value]): Value = match toText(fmtV) {
        case None => Value.Null
        case Some(fmt) =>
            let n = String.length(fmt);
            def go(i, rest, acc) = {
                if (i >= n) Value.Text(acc)
                else {
                    let c = String.charAt(i, fmt);
                    if (c != '%') go(i + 1, rest, acc + Char.toString(c))
                    else if (i + 1 < n and String.charAt(i + 1, fmt) == '%') go(i + 2, rest, acc + "%")
                    else {
                        // flags, width, precision, conversion
                        def flags(j, left, zero) = if (j < n and String.charAt(j, fmt) == '-') flags(j + 1, true, zero) else if (j < n and String.charAt(j, fmt) == '0') flags(j + 1, left, true) else (j, left, zero);
                        let (j1, left, zero) = flags(i + 1, false, false);
                        def num(j, acc0) = if (j < n and Char.isAsciiDigit(String.charAt(j, fmt))) num(j + 1, acc0 * 10 + Option.getWithDefault(0, Char.getNumericValue(String.charAt(j, fmt)))) else (j, acc0);
                        let (j2, width) = num(j1, 0);
                        let (j3, precision) = if (j2 < n and String.charAt(j2, fmt) == '.') { let (j, pr) = num(j2 + 1, 0); (j, Some(pr)) } else (j2, None);
                        if (j3 >= n) Value.Null
                        else {
                            let (arg, more) = match rest { case a :: r => (a, r) case Nil => (Value.Null, Nil) };
                            let body = match String.charAt(j3, fmt) {
                                case 'd' => Some(intText(arg))
                                case 'i' => Some(intText(arg))
                                case 's' => Some(match precision { case Some(pr) => String.takeLeft(pr, Option.getWithDefault("", toText(arg))) case None => Option.getWithDefault("", toText(arg)) })
                                case 'f' => Some(fixedText(arg, Option.getWithDefault(6, precision)))
                                case 'x' => Some(hexText(arg, false))
                                case 'X' => Some(hexText(arg, true))
                                case _   => None
                            };
                            match body {
                                case None => Value.Null
                                case Some(text) =>
                                    let padded =
                                        if (String.length(text) >= width) text
                                        else if (left) String.padRight(width, ' ', text)
                                        else if (zero and String.startsWith(prefix = "-", text)) "-" + String.padLeft(width - 1, '0', String.dropLeft(1, text))
                                        else if (zero) String.padLeft(width, '0', text)
                                        else String.padLeft(width, ' ', text);
                                    go(j3 + 1, more, acc + padded)
                            }
                        }
                    }
                }
            };
            go(0, args, "")
    }

    def intText(v: Value): String = match castToInteger(v) {
        case Value.Integer(i) => "${i}"
        case _                => "0"
    }

    ///
    /// Fixed-point text with `places` decimals, rounded half away from zero.
    ///
    def fixedText(v: Value, places: Int32): String = match toNumeric(v) {
        case Value.Null => fixedText(Value.Integer(0i64), places)
        case num =>
            let r = match num { case Value.Integer(i) => Int64.toFloat64(i) case Value.Real(x) => x case _ => 0.0f64 };
            let scale = Float64.pow(base = 10.0f64, Int32.toFloat64(places));
            let scaled = Float64.clampToInt64(min = Int64.minValue(), max = Int64.maxValue(), nanValue = 0i64, Float64.floor(Float64.abs(r) * scale + 0.5f64));
            let unit = Float64.clampToInt64(min = 1i64, max = Int64.maxValue(), nanValue = 1i64, scale);
            let whole = scaled / unit;
            let frac = scaled - whole * unit;
            let sign = if (r < 0.0f64 and scaled != 0i64) "-" else "";
            if (places == 0) "${sign}${whole}" else "${sign}${whole}.${String.padLeft(places, '0', "${frac}")}"
    }

    def hexText(v: Value, upper: Bool): String = match castToInteger(v) {
        case Value.Integer(i) =>
            let digits = if (upper) "0123456789ABCDEF" else "0123456789abcdef";
            def go(x, acc) = if (x == 0i64) acc else go(Int64.logicalRightShift(dist = 4, x), Char.toString(String.charAt(Int64.clampToInt32(min = 0, max = 15, Int64.bitwiseAnd(x, 15i64)), digits)) + acc);
            if (i == 0i64) "0" else go(i, "")
        case _ => "0"
    }

    def mapText(f: String -> String, v: Value): Value = match toText(v) {
        case Some(s) => Value.Text(f(s))
        case None    => Value.Null
    }

    def coalesce(args: List[Value]): Value = match args {
        case Nil                => Value.Null
        case Value.Null :: rest => coalesce(rest)
        case v :: _             => v
    }

    def extremum(args: List[Value], want: Comparison): Value =
        if (List.exists(v -> v == Value.Null, args)) Value.Null
        else match args {
            case Nil => Value.Null
            case first :: rest => List.foldLeft((best, v) -> if (compare(v, best) == want) v else best, first, rest)
        }

    ///
    /// `substr(s, start [, len])` with SQLite's 1-based, negative-aware indexing.
    ///
    def substr(s: Value, start: Value, len: Option[Value]): Value = match (toText(s), castToInteger(start)) {
        case (Some(text), Value.Integer(st)) =>
            let n = Int32.toInt64(String.length(text));
            let lenV = match len { case Some(l) => castToInteger(l) case None => Value.Integer(n + 1i64) };
            match lenV {
                case Value.Integer(l0) =>
                    // Translate to a 0-based [from, to) range the way SQLite does.
                    let (p0, l1) = if (st < 0i64) (n + st, l0) else if (st == 0i64) (0i64, l0 - 1i64) else (st - 1i64, l0);
                    let (lo, hi) = if (l1 < 0i64) (p0 + l1, p0) else (p0, p0 + l1);
                    let f = Int64.clampToInt32(min = 0, max = Int32.maxValue(), Int64.max(0i64, Int64.min(n, lo)));
                    let t = Int64.clampToInt32(min = 0, max = Int32.maxValue(), Int64.max(0i64, Int64.min(n, hi)));
                    Value.Text(if (t <= f) "" else String.slice(start = f, end = t, text))
                case _ => Value.Null
            }
        case _ => Value.Null
    }

    def trimChars(v: Value, cs: Value, left: Bool, right: Bool): Value = match (toText(v), toText(cs)) {
        case (Some(s), Some(set)) =>
            let inSet = c -> String.contains(substr = Char.toString(c), set);
            let s1 = if (left) String.dropWhileLeft(inSet, s) else s;
            Value.Text(if (right) String.dropWhileRight(inSet, s1) else s1)
        case _ => Value.Null
    }

    ///
    /// `round(x, n)`: half away from zero, result is always a real.
    ///
    def round(v: Value, n: Value): Value = match (toNumeric(v), castToInteger(n)) {
        case (Value.Null, _) => Value.Null
        case (Value.Integer(i), Value.Integer(_)) => Value.Real(Int64.toFloat64(i))
        case (Value.Real(r), Value.Integer(places)) =>
            let p = Int64.clampToInt32(min = 0, max = 30, places);
            let scale = Float64.pow(base = 10.0f64, Int32.toFloat64(p));
            let scaled = Float64.abs(r) * scale;
            let rounded = Float64.floor(scaled + 0.5f64) / scale;
            Value.Real(if (r < 0.0f64) -rounded else rounded)
        case _ => Value.Null
    }

}
