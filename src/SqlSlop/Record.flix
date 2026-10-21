///
/// The SQLite record format: a header of serial types followed by the
/// column values. See https://www.sqlite.org/fileformat2.html#record_format.
///
pub mod SqlSlop.Record {

    use SqlSlop.Bytes
    use SqlSlop.Fail
    use SqlSlop.Fail.Fail
    use SqlSlop.Value.Value

    ///
    /// Decodes the record stored in `payload` into one value per column.
    ///
    /// A table's `INTEGER PRIMARY KEY` column is stored as `Null` here; the
    /// schema layer substitutes the rowid.
    ///
    pub def decode(payload: Vector[Int8]): Vector[Value] \ Fail =
        let total = Vector.length(payload);
        if (total == 0) Fail.corrupt("record has no header")
        else {
            let (headerSize, n) = Bytes.varint(0, payload);
            if (headerSize < Int32.toInt64(n) or headerSize > Int32.toInt64(total))
                Fail.corrupt("record header size ${headerSize} does not fit in ${total} bytes")
            else region rc {
                let out = MutList.empty(rc);
                let hdrEnd = Int64.clampToInt32(min = 0, max = Int32.maxValue(), headerSize);
                def loop(hpos, bpos) = {
                    if (hpos >= hdrEnd) ()
                    else {
                        let (serial, m) = Bytes.varint(hpos, payload);
                        let size = serialTypeSize(serial);
                        if (bpos + size > total)
                            Fail.corrupt("record body overruns payload: serial type ${serial} at ${bpos}")
                        else {
                            MutList.push(decodeValue(serial, bpos, payload), out);
                            loop(hpos + m, bpos + size)
                        }
                    }
                };
                loop(n, hdrEnd);
                MutList.toVector(out)
            }
        }

    ///
    /// Returns the number of body bytes used by a serial type.
    ///
    pub def serialTypeSize(serial: Int64): Int32 = match serial {
        case 0i64 => 0
        case 1i64 => 1
        case 2i64 => 2
        case 3i64 => 3
        case 4i64 => 4
        case 5i64 => 6
        case 6i64 => 8
        case 7i64 => 8
        case 8i64 => 0
        case 9i64 => 0
        case 10i64 => 0
        case 11i64 => 0
        case s =>
            if (Int64.remainder(s, 2i64) == 0i64) Int64.clampToInt32(min = 0, max = Int32.maxValue(), (s - 12i64) / 2i64)
            else Int64.clampToInt32(min = 0, max = Int32.maxValue(), (s - 13i64) / 2i64)
    }

    ///
    /// Decodes the value of `serial` type whose body starts at `pos`.
    ///
    def decodeValue(serial: Int64, pos: Int32, payload: Vector[Int8]): Value \ Fail = match serial {
        case 0i64  => Value.Null
        case 1i64  => Value.Integer(Int8.toInt64(Vector.get(pos, payload)))
        case 2i64  => Value.Integer(Bytes.i16be(pos, payload))
        case 3i64  => Value.Integer(Bytes.i24be(pos, payload))
        case 4i64  => Value.Integer(Int32.toInt64(Bytes.i32be(pos, payload)))
        case 5i64  => Value.Integer(Bytes.i48be(pos, payload))
        case 6i64  => Value.Integer(Bytes.i64be(pos, payload))
        case 7i64  => Value.Real(Bytes.float64be(pos, payload))
        case 8i64  => Value.Integer(0i64)
        case 9i64  => Value.Integer(1i64)
        case 10i64 => Fail.corrupt("reserved serial type 10")
        case 11i64 => Fail.corrupt("reserved serial type 11")
        case s =>
            let size = serialTypeSize(s);
            if (Int64.remainder(s, 2i64) == 0i64) Value.Blob(Bytes.slice(pos, size, payload))
            else Value.Text(Bytes.sliceStr(pos, size, payload))
    }

}
