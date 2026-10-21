///
/// The parser's position in the token stream, as an effect, so that the
/// recursive-descent functions stay free of state threading.
///
pub mod SqlSlop.Sql.Cursor {

    use SqlSlop.Sql.Token.Spanned
    use SqlSlop.Sql.Token.Token

    pub eff Cursor {
        // The current token (`Eof` once the input is exhausted).
        def peek(): Token
        // The token `k` positions ahead.
        def peekAt(k: Int32): Token
        // Character offset of the current token.
        def position(): Int32
        // Moves to the next token; stays on `Eof`.
        def advance(): Unit
        // Character offset just after the most recently consumed token.
        def lastEnd(): Int32
        // The original SQL text between two character offsets.
        def source(start: Int32, end: Int32): String
    }

    ///
    /// Handles `Cursor` over `tokens`, which must end with `Eof`.
    ///
    pub def runWith(sql: String, tokens: Vector[Spanned], f: Unit -> a \ ef): a \ (ef - Cursor) = region rc {
        let idx = Ref.fresh(rc, 0);
        let n = Vector.length(tokens);
        let at = i -> if (i < n) Vector.get(i, tokens) else Vector.get(n - 1, tokens);
        run {
            f()
        } with handler Cursor {
            def peek(k)      = k((at(Ref.get(idx)))#token)
            def peekAt(d, k) = k((at(Ref.get(idx) + d))#token)
            def position(k)  = k((at(Ref.get(idx)))#pos)
            def advance(k)   = {
                if (Ref.get(idx) < n - 1) Ref.put(Ref.get(idx) + 1, idx) else ();
                k()
            }
            def lastEnd(k)   = k(if (Ref.get(idx) == 0) 0 else (at(Ref.get(idx) - 1))#end)
            def source(s, e, k) = k(String.slice(start = s, end = e, sql))
        }
    }

}
