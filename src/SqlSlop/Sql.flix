///
/// SQL front end: `Token`/`Lexer` turn text into tokens, `Parser` builds
/// the `Ast` for the supported subset of `SELECT` and `CREATE TABLE/INDEX`.
///
pub mod SqlSlop.Sql {

    ///
    /// Words that cannot be used as bare identifiers.
    ///
    pub def isReserved(word: String): Bool =
        Set.memberOf(String.toUpperCase(word), reservedWords())

    def reservedWords(): Set[String] = Set#{
        "SELECT", "FROM", "WHERE", "AND", "OR", "NOT", "NULL", "IS", "IN", "LIKE", "GLOB", "BETWEEN",
        "CASE", "WHEN", "THEN", "ELSE", "END", "CAST", "AS", "ON", "JOIN", "GROUP", "ORDER", "BY",
        "HAVING", "LIMIT", "OFFSET", "DISTINCT", "ALL", "EXISTS", "CREATE", "TABLE", "INDEX",
        "PRIMARY", "CONSTRAINT", "FOREIGN", "REFERENCES", "UNIQUE", "CHECK", "DEFAULT", "COLLATE",
        "INTO", "VALUES", "INSERT", "UPDATE", "DELETE", "SET", "LEFT", "INNER", "CROSS", "NATURAL",
        "OUTER", "USING", "ESCAPE", "ISNULL", "NOTNULL", "TO", "UNION", "INTERSECT", "EXCEPT", "RIGHT", "FULL", "WITH", "RECURSIVE", "OVER", "WINDOW"
    }

}
