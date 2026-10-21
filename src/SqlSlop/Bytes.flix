///
/// Pure decoders over `Vector[Int8]` for the SQLite file format:
/// big-endian unsigned and signed integers, SQLite varints, and IEEE 754
/// binary64 doubles.
///
/// Offsets are zero-based and unchecked: callers guarantee that the bytes
/// they ask for exist, exactly as SQLite's own `get4byte` does.
///
pub mod SqlSlop.Bytes {

    ///
    /// Returns the unsigned byte at `i` as a value in `0..255`.
    ///
    pub def u8(i: Int32, v: Vector[Int8]): Int32 =
        Int32.bitwiseAnd(Int8.toInt32(Vector.get(i, v)), 0xFF)

    ///
    /// Returns the big-endian unsigned 16-bit integer at `i`.
    ///
    pub def u16be(i: Int32, v: Vector[Int8]): Int32 =
        Int32.bitwiseOr(Int32.leftShift(u8(i, v), 8), u8(i + 1, v))

    ///
    /// Returns the big-endian unsigned 32-bit integer at `i`, widened to
    /// `Int64` so that values above `2^31` keep their sign.
    ///
    pub def u32be(i: Int32, v: Vector[Int8]): Int64 =
        Int64.bitwiseOr(
            Int64.leftShift(Int32.toInt64(u16be(i, v)), 16),
            Int32.toInt64(u16be(i + 2, v)))

    ///
    /// Returns the big-endian signed 32-bit integer at `i`.
    ///
    pub def i32be(i: Int32, v: Vector[Int8]): Int32 =
        Int32.bitwiseOr(Int32.leftShift(u16be(i, v), 16), u16be(i + 2, v))

    ///
    /// Returns the big-endian signed 16-bit integer at `i`.
    ///
    pub def i16be(i: Int32, v: Vector[Int8]): Int64 = signExtend(16, Int32.toInt64(u16be(i, v)))

    ///
    /// Returns the big-endian signed 24-bit integer at `i`.
    ///
    pub def i24be(i: Int32, v: Vector[Int8]): Int64 =
        signExtend(24, Int64.bitwiseOr(Int64.leftShift(Int32.toInt64(u8(i, v)), 16), Int32.toInt64(u16be(i + 1, v))))

    ///
    /// Returns the big-endian signed 48-bit integer at `i`.
    ///
    pub def i48be(i: Int32, v: Vector[Int8]): Int64 =
        signExtend(48, Int64.bitwiseOr(Int64.leftShift(Int32.toInt64(u16be(i, v)), 32), u32be(i + 2, v)))

    ///
    /// Sign-extends the low `bits` bits of `x` to 64 bits.
    ///
    def signExtend(bits: Int32, x: Int64): Int64 =
        Int64.rightShift(Int64.leftShift(x, 64 - bits), 64 - bits)

    ///
    /// Returns the big-endian signed 64-bit integer at `i`.
    ///
    pub def i64be(i: Int32, v: Vector[Int8]): Int64 =
        Int64.bitwiseOr(Int64.leftShift(u32be(i, v), 32), u32be(i + 4, v))

    ///
    /// Decodes the SQLite varint starting at `i`.
    ///
    /// A varint is 1 to 9 bytes, big-endian. The high bit of each of the
    /// first eight bytes is a continuation flag and the low seven bits are
    /// payload; a ninth byte, if present, contributes all eight bits.
    /// Returns the value and the number of bytes consumed.
    ///
    pub def varint(i: Int32, v: Vector[Int8]): (Int64, Int32) =
        def loop(k, acc) = {
            let b = u8(i + k, v);
            if (k == 8)
                (Int64.bitwiseOr(Int64.leftShift(acc, 8), Int32.toInt64(b)), 9)
            else {
                let acc1 = Int64.bitwiseOr(Int64.leftShift(acc, 7), Int32.toInt64(Int32.bitwiseAnd(b, 0x7F)));
                if (b < 0x80) (acc1, k + 1) else loop(k + 1, acc1)
            }
        };
        loop(0, 0i64)

    ///
    /// Returns the big-endian IEEE 754 binary64 value at `i`.
    ///
    pub def float64be(i: Int32, v: Vector[Int8]): Float64 = float64FromBits(i64be(i, v))

    ///
    /// Reinterprets the 64 bits of `bits` as an IEEE 754 binary64 value.
    ///
    /// The value is rebuilt as `mantissa * 2^(exponent - 1075)`. Both factors
    /// are exact doubles (the mantissa is below `2^53` and the power of two
    /// is within the subnormal range), so the product is bit-exact.
    ///
    pub def float64FromBits(bits: Int64): Float64 =
        let negative = bits < 0i64;
        let exponent = Int64.bitwiseAnd(Int64.logicalRightShift(dist = 52, bits), 0x7FFi64);
        let mantissa = Int64.bitwiseAnd(bits, 0xFFFFFFFFFFFFFi64);
        let magnitude =
            if (exponent == 0x7FFi64) {
                if (mantissa == 0i64) Float64.positiveInfinity() else Float64.nan()
            } else if (exponent == 0i64) {
                // Subnormal: no implicit leading bit, fixed exponent of -1074.
                Int64.toFloat64(mantissa) * Float64.pow(base = 2.0f64, -1074.0f64)
            } else {
                let m = Int64.bitwiseOr(mantissa, 0x10000000000000i64);
                let e = Int64.toFloat64(exponent - 1075i64);
                Int64.toFloat64(m) * Float64.pow(base = 2.0f64, e)
            };
        if (negative) -magnitude else magnitude

    ///
    /// Returns the `len` bytes starting at `start`.
    ///
    pub def slice(start: Int32, len: Int32, v: Vector[Int8]): Vector[Int8] =
        Vector.slice(start = start, end = start + len, v)

    ///
    /// Decodes the `len` bytes starting at `start` as UTF-8 text.
    ///
    pub def sliceStr(start: Int32, len: Int32, v: Vector[Int8]): String =
        String.fromBytes(slice(start, len, v))

}
