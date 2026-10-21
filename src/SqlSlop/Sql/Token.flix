///
/// Lexical tokens. Keywords are not distinguished from identifiers here:
/// the parser decides by context, as SQLite does for its "fallback"
/// keywords.
///
pub mod SqlSlop.Sql.Token {

    pub enum Token with Eq, ToString {
        // A bare word: an identifier or a keyword.
        case Word(String)
        // A quoted identifier: "x", `x` or [x], quotes removed.
        case Quoted(String)
        case IntLit(Int64)
        case RealLit(Float64)
        case StrLit(String)
        case BlobLit(Vector[Int8])
        // Punctuation or operator, e.g. "(", "||", "<=".
        case Sym(String)
        case Eof
    }

    ///
    /// A token with the character offsets where it starts and ends.
    ///
    pub type alias Spanned = { token = Token, pos = Int32, end = Int32 }

    ///
    /// Returns `true` if `t` is the bare word `kw`, ignoring case. `kw` is upper case.
    ///
    pub def isWord(kw: String, t: Token): Bool = match t {
        case Token.Word(w) => String.toUpperCase(w) == kw
        case _             => false
    }

    ///
    /// Describes a token for error messages.
    ///
    pub def describe(t: Token): String = match t {
        case Token.Word(w)    => "'${w}'"
        case Token.Quoted(s)  => "identifier \"${s}\""
        case Token.IntLit(i)  => "number ${i}"
        case Token.RealLit(r) => "number ${r}"
        case Token.StrLit(s)  => "string '${s}'"
        case Token.BlobLit(_) => "blob literal"
        case Token.Sym(s)     => "'${s}'"
        case Token.Eof        => "end of input"
    }

}
