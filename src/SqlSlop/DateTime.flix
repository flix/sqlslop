///
/// SQLite's date and time functions on its own representation: a Julian
/// day in milliseconds (`iJD`) plus cached calendar and clock fields, with
/// the same algorithms and the same loose validation as `date.c`.
///
pub mod SqlSlop.DateTime {

    use SqlSlop.Value.Value

    ///
    /// A date-time value. `iJD` is milliseconds since noon on 24 Nov 4714 BC
    /// (proleptic Gregorian); the calendar and clock fields are valid only
    /// when their flag says so and are recomputed from `iJD` on demand.
    ///
    pub type alias Dt = {
        iJD = Int64, validJD = Bool,
        y = Int32, mo = Int32, d = Int32, validYMD = Bool,
        h = Int32, mi = Int32, s = Float64, validHMS = Bool,
        // the number a numeric time-value was given as, for the 'unixepoch' modifier
        raw = Option[Float64]
    }

    def msPerDay(): Int64 = 86400000i64

    ///
    /// Parses a time-value: `YYYY-MM-DD`, with an optional `T` or space and
    /// `HH:MM[:SS[.SSS]]`, an optional trailing `Z`; `HH:MM[:SS[.SSS]]` alone
    /// (on 2000-01-01); or a number, read as a Julian day. `now` is not
    /// supported (no clock), nor are time zones.
    ///
    pub def parse(v: Value): Option[Dt] = match v {
        case Value.Text(t)    => parseText(String.trim(t))
        case Value.Integer(i) => Some(fromJulian(Int64.toFloat64(i)))
        case Value.Real(r)    => Some(fromJulian(r))
        case _                => None
    }

    def fromJulian(jd: Float64): Dt =
        { iJD = Float64.clampToInt64(min = Int64.minValue(), max = Int64.maxValue(), nanValue = 0i64, jd * 86400000.0f64), validJD = true,
          y = 0, mo = 0, d = 0, validYMD = false, h = 0, mi = 0, s = 0.0f64, validHMS = false, raw = Some(jd) }

    def empty(): Dt =
        { iJD = 0i64, validJD = false, y = 2000, mo = 1, d = 1, validYMD = false, h = 0, mi = 0, s = 0.0f64, validHMS = false, raw = None }

    def parseText(t: String): Option[Dt] =
        let n = String.length(t);
        let digit = i -> if (i < n and Char.isAsciiDigit(String.charAt(i, t))) Option.getWithDefault(0, Char.getNumericValue(String.charAt(i, t))) else -1;
        let digits = (start, count) -> {
            def go(i, acc) = if (i >= start + count) Some(acc) else { let d = digit(i); if (d < 0) None else go(i + 1, acc * 10 + d) };
            go(start, 0)
        };
        let is = (i, c) -> i < n and String.charAt(i, t) == c;
        // HH:MM[:SS[.fff]] starting at `start`; returns fields and end index
        let clock = start -> match (digits(start, 2), is(start + 2, ':'), digits(start + 3, 2)) {
            case (Some(h), true, Some(mi)) =>
                let (sec, end0) = match (is(start + 5, ':'), digits(start + 6, 2)) {
                    case (true, Some(s)) =>
                        if (is(start + 8, '.')) {
                            def frac(i, acc, scale) = if (i < n and Char.isAsciiDigit(String.charAt(i, t))) frac(i + 1, acc + Int32.toFloat64(digit(i)) * scale, scale / 10.0f64) else (acc, i);
                            let (f, e) = frac(start + 9, 0.0f64, 0.1f64);
                            (Int32.toFloat64(s) + f, e)
                        } else (Int32.toFloat64(s), start + 8)
                    case _ => (0.0f64, start + 5)
                };
                if (h > 24 or mi > 59 or sec >= 60.0f64) None else Some((h, mi, sec, end0))
            case _ => None
        };
        let finish = (dt, end0) -> {
            let end1 = if (is(end0, 'Z') or is(end0, 'z')) end0 + 1 else end0;
            if (String.isEmpty(String.trim(String.dropLeft(end1, t)))) Some(dt) else None
        };
        match (digits(0, 4), is(4, '-'), digits(5, 2), is(7, '-'), digits(8, 2)) {
            case (Some(y), true, Some(mo), true, Some(d)) =>
                if (mo < 1 or mo > 12 or d < 1 or d > 31) None
                else {
                    let base = { iJD = 0i64, validJD = false, y = y, mo = mo, d = d, validYMD = true, h = 0, mi = 0, s = 0.0f64, validHMS = false, raw = None };
                    if (n == 10) Some(base)
                    else if (is(10, 'T') or is(10, ' ')) match clock(11) {
                        case Some((h, mi, s, end0)) => finish({ iJD = 0i64, validJD = false, y = y, mo = mo, d = d, validYMD = true, h = h, mi = mi, s = s, validHMS = true, raw = None }, end0)
                        case None => None
                    }
                    else None
                }
            case _ => match clock(0) {
                case Some((h, mi, s, end0)) => finish({ iJD = 0i64, validJD = false, y = 2000, mo = 1, d = 1, validYMD = true, h = h, mi = mi, s = s, validHMS = true, raw = None }, end0)
                case None => None
            }
        }

    ///
    /// Computes `iJD` from the calendar and clock fields (`date.c: computeJD`).
    ///
    pub def computeJD(dt: Dt): Dt =
        if (dt#validJD) dt
        else {
            let (y0, mo0, d0) = if (dt#validYMD) (dt#y, dt#mo, dt#d) else (2000, 1, 1);
            let (y, mo) = if (mo0 <= 2) (y0 - 1, mo0 + 12) else (y0, mo0);
            let a = y / 100;
            let b = 2 - a + a / 4;
            let x1 = 36525 * (y + 4716) / 100;
            let x2 = 306001 * (mo + 1) / 10000;
            let days = Int32.toFloat64(x1 + x2 + d0 + b) - 1524.5f64;
            let dayMs = Float64.clampToInt64(min = Int64.minValue(), max = Int64.maxValue(), nanValue = 0i64, days * 86400000.0f64);
            let timeMs = if (dt#validHMS)
                Int32.toInt64(dt#h) * 3600000i64 + Int32.toInt64(dt#mi) * 60000i64
                    + Float64.clampToInt64(min = Int64.minValue(), max = Int64.maxValue(), nanValue = 0i64, dt#s * 1000.0f64 + 0.5f64)
                else 0i64;
            { iJD = dayMs + timeMs, validJD = true, y = dt#y, mo = dt#mo, d = dt#d, validYMD = dt#validYMD, h = dt#h, mi = dt#mi, s = dt#s, validHMS = dt#validHMS, raw = dt#raw }
        }

    ///
    /// Computes the calendar fields from `iJD` (`date.c: computeYMD`).
    ///
    pub def computeYMD(dt0: Dt): Dt =
        if (dt0#validYMD) dt0
        else {
            let dt = computeJD(dt0);
            let z = Int64.clampToInt32(min = Int32.minValue(), max = Int32.maxValue(), (dt#iJD + 43200000i64) / msPerDay());
            let a0 = Float64.clampToInt32(min = Int32.minValue(), max = Int32.maxValue(), nanValue = 0, (Int32.toFloat64(z) - 1867216.25f64) / 36524.25f64);
            let a = z + 1 + a0 - a0 / 4;
            let b = a + 1524;
            let c = Float64.clampToInt32(min = Int32.minValue(), max = Int32.maxValue(), nanValue = 0, (Int32.toFloat64(b) - 122.1f64) / 365.25f64);
            let d = 36525 * Int32.bitwiseAnd(c, 32767) / 100;
            let e = Float64.clampToInt32(min = Int32.minValue(), max = Int32.maxValue(), nanValue = 0, Int32.toFloat64(b - d) / 30.6001f64);
            let x1 = Float64.clampToInt32(min = Int32.minValue(), max = Int32.maxValue(), nanValue = 0, 30.6001f64 * Int32.toFloat64(e));
            let day = b - d - x1;
            let month = if (e < 14) e - 1 else e - 13;
            let year = if (month > 2) c - 4716 else c - 4715;
            { iJD = dt#iJD, validJD = true, y = year, mo = month, d = day, validYMD = true, h = dt#h, mi = dt#mi, s = dt#s, validHMS = dt#validHMS, raw = dt#raw }
        }

    ///
    /// Computes the clock fields from `iJD` (`date.c: computeHMS`).
    ///
    pub def computeHMS(dt0: Dt): Dt =
        if (dt0#validHMS) dt0
        else {
            let dt = computeJD(dt0);
            let ms = Int64.clampToInt32(min = 0, max = Int32.maxValue(), Int64.remainder(dt#iJD + 43200000i64, msPerDay()));
            let whole = ms / 1000;
            let frac = Int32.toFloat64(ms - whole * 1000) / 1000.0f64;
            let h = whole / 3600;
            let rest = whole - h * 3600;
            let mi = rest / 60;
            let sec = rest - mi * 60;
            { iJD = dt#iJD, validJD = true, y = dt#y, mo = dt#mo, d = dt#d, validYMD = dt#validYMD, h = h, mi = mi, s = Int32.toFloat64(sec) + frac, validHMS = true, raw = dt#raw }
        }

    def computeYMDHMS(dt: Dt): Dt = computeHMS(computeYMD(dt))

    def withYMD(dt: Dt, y: Int32, mo: Int32, d: Int32): Dt =
        { iJD = dt#iJD, validJD = false, y = y, mo = mo, d = d, validYMD = true, h = dt#h, mi = dt#mi, s = dt#s, validHMS = dt#validHMS, raw = None }

    def withHMS(dt: Dt, h: Int32, mi: Int32, s: Float64): Dt =
        { iJD = dt#iJD, validJD = false, y = dt#y, mo = dt#mo, d = dt#d, validYMD = dt#validYMD, h = h, mi = mi, s = s, validHMS = true, raw = None }

    def withJD(iJD: Int64): Dt =
        { iJD = iJD, validJD = true, y = 0, mo = 0, d = 0, validYMD = false, h = 0, mi = 0, s = 0.0f64, validHMS = false, raw = None }

    ///
    /// Applies one modifier; `None` for an unknown or unsupported one.
    /// `first` says whether this is the first modifier (for 'unixepoch').
    ///
    pub def applyModifier(dt: Dt, modifier: String, first: Bool): Option[Dt] =
        let m = String.toLowerCase(String.trim(modifier));
        if (m == "start of month") { let x = computeYMDHMS(dt); Some(withHMS(withYMD(x, x#y, x#mo, 1), 0, 0, 0.0f64)) }
        else if (m == "start of year") { let x = computeYMDHMS(dt); Some(withHMS(withYMD(x, x#y, 1, 1), 0, 0, 0.0f64)) }
        else if (m == "start of day") { let x = computeYMDHMS(dt); Some(withHMS(x, 0, 0, 0.0f64)) }
        else if (m == "unixepoch") match dt#raw {
            case Some(secs) if first => Some(withJD(Float64.clampToInt64(min = Int64.minValue(), max = Int64.maxValue(), nanValue = 0i64, secs * 1000.0f64 + 210866760000000.0f64)))
            case _ => None
        }
        else if (String.startsWith(prefix = "weekday ", m)) match Int32.fromString(String.trim(String.dropLeft(8, m))) {
            case Some(nDay) if nDay >= 0 and nDay <= 6 =>
                let x = computeJD(computeYMDHMS(dt));
                let z0 = Int64.clampToInt32(min = 0, max = 6, Int64.remainder((x#iJD + 129600000i64) / msPerDay(), 7i64));
                let z = if (z0 > nDay) z0 - 7 else z0;
                Some(withJD(x#iJD + Int32.toInt64(nDay - z) * msPerDay()))
            case _ => None
        }
        else match String.indexOf(substr = " ", m) {
            case None => None
            case Some(sp) => match Float64.fromString(String.takeLeft(sp, m)) {
                case None => None
                case Some(amount) =>
                    let unit = String.trim(String.dropLeft(sp + 1, m));
                    let x = computeJD(dt);
                    let shiftMs = ms -> Some(withJD(x#iJD + Float64.clampToInt64(min = Int64.minValue(), max = Int64.maxValue(), nanValue = 0i64, amount * ms + (if (amount < 0.0f64) -0.5f64 else 0.5f64))));
                    if (unit == "day" or unit == "days") shiftMs(86400000.0f64)
                    else if (unit == "hour" or unit == "hours") shiftMs(3600000.0f64)
                    else if (unit == "minute" or unit == "minutes") shiftMs(60000.0f64)
                    else if (unit == "second" or unit == "seconds") shiftMs(1000.0f64)
                    else if (unit == "month" or unit == "months") {
                        let y0 = computeYMDHMS(dt);
                        let whole = Float64.clampToInt32(min = Int32.minValue(), max = Int32.maxValue(), nanValue = 0, amount);
                        let frac = amount - Int32.toFloat64(whole);
                        let mo1 = y0#mo + whole;
                        let carry = if (mo1 > 0) (mo1 - 1) / 12 else (mo1 - 12) / 12;
                        let moved = computeJD(withYMD(y0, y0#y + carry, mo1 - carry * 12, y0#d));
                        Some(withJD(moved#iJD + Float64.clampToInt64(min = Int64.minValue(), max = Int64.maxValue(), nanValue = 0i64, frac * 30.0f64 * 86400000.0f64)))
                    }
                    else if (unit == "year" or unit == "years") {
                        let y0 = computeYMDHMS(dt);
                        let whole = Float64.clampToInt32(min = Int32.minValue(), max = Int32.maxValue(), nanValue = 0, amount);
                        let frac = amount - Int32.toFloat64(whole);
                        let moved = computeJD(withYMD(y0, y0#y + whole, y0#mo, y0#d));
                        Some(withJD(moved#iJD + Float64.clampToInt64(min = Int64.minValue(), max = Int64.maxValue(), nanValue = 0i64, frac * 365.0f64 * 86400000.0f64)))
                    }
                    else None
            }
        }

    ///
    /// Parses a time-value and applies modifiers in order.
    ///
    pub def resolve(value: Value, modifiers: List[Value]): Option[Dt] =
        def go(acc, rest, first) = match (acc, rest) {
            case (None, _) => None
            case (some, Nil) => some
            case (Some(dt), m :: more) => match m {
                case Value.Text(t) => go(applyModifier(dt, t, first), more, false)
                case _ => None
            }
        };
        go(parse(value), modifiers, true)

    def pad2(n: Int32): String = if (n < 10) "0${n}" else "${n}"

    def pad3(n: Int32): String = if (n < 10) "00${n}" else if (n < 100) "0${n}" else "${n}"

    def pad4(n: Int32): String = if (n < 0) "-${pad4(-n)}" else if (n < 10) "000${n}" else if (n < 100) "00${n}" else if (n < 1000) "0${n}" else "${n}"

    pub def dateString(dt0: Dt): String =
        let dt = computeYMD(dt0);
        "${pad4(dt#y)}-${pad2(dt#mo)}-${pad2(dt#d)}"

    pub def timeString(dt0: Dt): String =
        let dt = computeHMS(dt0);
        "${pad2(dt#h)}:${pad2(dt#mi)}:${pad2(Float64.clampToInt32(min = 0, max = 59, nanValue = 0, dt#s))}"

    pub def dateTimeString(dt: Dt): String = "${dateString(dt)} ${timeString(dt)}"

    pub def julianDay(dt0: Dt): Float64 =
        let dt = computeJD(dt0);
        Int64.toFloat64(dt#iJD) / 86400000.0f64

    pub def unixEpoch(dt0: Dt): Int64 =
        let dt = computeJD(dt0);
        (dt#iJD - 210866760000000i64) / 1000i64

    ///
    /// `strftime`: %d %f %H %j %J %m %M %s %S %w %Y %%; `None` on an unknown directive.
    ///
    pub def strftime(fmt: String, dt0: Dt): Option[String] =
        let dt = computeJD(computeHMS(computeYMD(dt0)));
        let n = String.length(fmt);
        def go(i, acc) = {
            if (i >= n) Some(acc)
            else {
                let c = String.charAt(i, fmt);
                if (c != '%') go(i + 1, acc + Char.toString(c))
                else if (i + 1 >= n) None
                else {
                    let piece = match String.charAt(i + 1, fmt) {
                        case 'd' => Some(pad2(dt#d))
                        case 'f' => {
                            let ms = Float64.clampToInt32(min = 0, max = 59999, nanValue = 0, dt#s * 1000.0f64 + 0.5f64);
                            Some("${pad2(ms / 1000)}.${pad3(Int32.remainder(ms, 1000))}")
                        }
                        case 'H' => Some(pad2(dt#h))
                        case 'j' => {
                            let jan1 = computeJD(withYMD(empty(), dt#y, 1, 1));
                            let z = (dt#iJD + 43200000i64) / msPerDay();
                            let z1 = (jan1#iJD + 43200000i64) / msPerDay();
                            Some(pad3(Int64.clampToInt32(min = 0, max = 366, z - z1 + 1i64)))
                        }
                        case 'J' => Some(SqlSlop.Eval.realToTextDigits(julianDay(dt), 16))
                        case 'm' => Some(pad2(dt#mo))
                        case 'M' => Some(pad2(dt#mi))
                        case 's' => Some("${unixEpoch(dt)}")
                        case 'S' => Some(pad2(Float64.clampToInt32(min = 0, max = 59, nanValue = 0, dt#s)))
                        case 'w' => Some("${Int64.remainder((dt#iJD + 129600000i64) / msPerDay(), 7i64)}")
                        case 'Y' => Some(pad4(dt#y))
                        case '%' => Some("%")
                        case _   => None
                    };
                    match piece {
                        case Some(p) => go(i + 2, acc + p)
                        case None    => None
                    }
                }
            }
        };
        go(0, "")

}
