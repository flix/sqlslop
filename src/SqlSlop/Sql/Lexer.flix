///
/// Turns SQL text into tokens with positions.
///
pub mod SqlSlop.Sql.Lexer {

    use SqlSlop.Fail.Fail
    use SqlSlop.SqlError.SqlError
    use SqlSlop.Sql.Token.Spanned
    use SqlSlop.Sql.Token.Token

    ///
    /// Tokenizes `sql`. The result always ends with `Eof`. Fails with
    /// `SqlError.Parse` on unterminated strings, comments or identifiers
    /// and on characters that cannot start a token.
    ///
    pub def tokenize(sql: String): Vector[Spanned] \ Fail = region rc {
        let out = MutList.empty(rc);
        let n = String.length(sql);
        let at = i -> String.charAt(i, sql);
        let sq = at0("'");
        let dq = at0("\"");
        let bt = at0("`");
        let push = (t, p, e) -> MutList.push({ token = t, pos = p, end = e }, out);
        // Scan from `i` while `pred` holds; returns the end index.
        def scanWhile(i, pred) = if (i < n and pred(at(i))) scanWhile(i + 1, pred) else i;
        // Body of a quoted string or identifier; `q` is the quote char and `qq` escapes it.
        def quoted(i, q, acc, start, what) = {
            if (i >= n) fail("unterminated ${what}", start)
            else if (at(i) == q) {
                if (i + 1 < n and at(i + 1) == q) quoted(i + 2, q, acc + Char.toString(q), start, what)
                else (acc, i + 1)
            } else quoted(i + 1, q, acc + Char.toString(at(i)), start, what)
        };
        def number(i) = {
            let isHex = at(i) == '0' and i + 1 < n and (at(i + 1) == 'x' or at(i + 1) == 'X');
            if (isHex) {
                let e = scanWhile(i + 2, Char.isHexDigit);
                match Int64.fromString("0" + String.slice(start = i + 1, end = e, sql)) {
                    case _ => match parseHex(String.slice(start = i + 2, end = e, sql)) {
                        case Some(v) => { push(Token.IntLit(v), i, e); e }
                        case None    => fail("invalid hex literal", i)
                    }
                }
            } else {
                let e1 = scanWhile(i, Char.isDigit);
                let e2 = if (e1 < n and at(e1) == '.') scanWhile(e1 + 1, Char.isDigit) else e1;
                let e3 =
                    if (e2 < n and (at(e2) == 'e' or at(e2) == 'E')) {
                        let s = if (e2 + 1 < n and (at(e2 + 1) == '+' or at(e2 + 1) == '-')) e2 + 2 else e2 + 1;
                        let e = scanWhile(s, Char.isDigit);
                        if (e == s) e2 else e
                    } else e2;
                let text = String.slice(start = i, end = e3, sql);
                if (e3 == e1) {
                    match Int64.fromString(text) {
                        case Some(v) => { push(Token.IntLit(v), i, e3); e3 }
                        case None    => match Float64.fromString(text) {
                            case Some(r) => { push(Token.RealLit(r), i, e3); e3 }
                            case None    => fail("invalid number '${text}'", i)
                        }
                    }
                } else match Float64.fromString(text) {
                    case Some(r) => { push(Token.RealLit(r), i, e3); e3 }
                    case None    => fail("invalid number '${text}'", i)
                }
            }
        };
        def loop(i) = {
            if (i >= n) push(Token.Eof, n, n)
            else {
                let c = at(i);
                if (Char.isWhitespace(c)) loop(i + 1)
                else if (c == '-' and i + 1 < n and at(i + 1) == '-') loop(scanWhile(i, ch -> ch != '\n'))
                else if (c == '/' and i + 1 < n and at(i + 1) == '*') {
                    match String.indexOf(substr = "*/", String.sliceRight(start = i + 2, sql)) {
                        case Some(k) => loop(i + 2 + k + 2)
                        case None    => fail("unterminated comment", i)
                    }
                }
                else if (Char.isDigit(c) or (c == '.' and i + 1 < n and Char.isDigit(at(i + 1)))) loop(number(i))
                else if (c == sq) {
                    let (s, e) = quoted(i + 1, sq, "", i, "string");
                    push(Token.StrLit(s), i, e);
                    loop(e)
                }
                else if ((c == 'x' or c == 'X') and i + 1 < n and at(i + 1) == sq) {
                    let (hex, e) = quoted(i + 2, sq, "", i, "blob literal");
                    match Util.Codec.decodeHex(hex) {
                        case Ok(bytes) if Int32.remainder(String.length(hex), 2) == 0 => { push(Token.BlobLit(bytes), i, e); loop(e) }
                        case _ => fail("invalid blob literal", i)
                    }
                }
                else if (c == dq or c == bt) {
                    let (s, e) = quoted(i + 1, c, "", i, "quoted identifier");
                    push(Token.Quoted(s), i, e);
                    loop(e)
                }
                else if (c == '[') {
                    let e = scanWhile(i + 1, ch -> ch != ']');
                    if (e >= n) fail("unterminated [identifier]", i)
                    else {
                        push(Token.Quoted(String.slice(start = i + 1, end = e, sql)), i, e + 1);
                        loop(e + 1)
                    }
                }
                else if (Char.isLetter(c) or c == '_') {
                    let e = scanWhile(i, ch -> Char.isLetterOrDigit(ch) or ch == '_' or ch == '$');
                    push(Token.Word(String.slice(start = i, end = e, sql)), i, e);
                    loop(e)
                }
                else {
                    let two = if (i + 1 < n) String.slice(start = i, end = i + 2, sql) else "";
                    if (List.memberOf(two, "||" :: "<=" :: ">=" :: "<>" :: "!=" :: "==" :: "<<" :: ">>" :: Nil)) {
                        push(Token.Sym(two), i, i + 2);
                        loop(i + 2)
                    } else if (List.memberOf(c, '(' :: ')' :: ',' :: '.' :: ';' :: '*' :: '+' :: '-' :: '/' :: '%' :: '=' :: '<' :: '>' :: '&' :: '|' :: '~' :: Nil)) {
                        push(Token.Sym(Char.toString(c)), i, i + 1);
                        loop(i + 1)
                    } else fail("unexpected character '${c}'", i)
                }
            }
        };
        loop(0);
        MutList.toVector(out)
    }

    def at0(s: String): Char = String.charAt(0, s)

    def fail(msg: String, p: Int32): Void \ Fail = Fail.fail(SqlError.Parse(msg, p))

    ///
    /// Parses hex digits into an Int64 (wrapping, as SQLite does).
    ///
    def parseHex(digits: String): Option[Int64] =
        if (String.isEmpty(digits) or String.length(digits) > 16) None
        else Some(List.foldLeft((acc, ch) -> Int64.bitwiseOr(Int64.leftShift(acc, 4), Int32.toInt64(hexValue(ch))), 0i64, String.toList(digits)))

    def hexValue(c: Char): Int32 =
        Option.getWithDefault(0, String.indexOf(substr = Char.toString(Char.toUpperCase(c)), "0123456789ABCDEF"))

}
