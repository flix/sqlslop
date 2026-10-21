///
/// Every error the engine can report, from I/O to SQL runtime errors.
///
pub mod SqlSlop.SqlError {

    pub enum SqlError with Eq, ToString {
        // The file could not be read.
        case Io(IoError)
        // The file is not a well-formed SQLite 3 database.
        case Corrupt(String)
        // The file is well-formed but uses a feature sqlslop does not implement.
        case Unsupported(String)
        // The SQL text is malformed; the `Int32` is the character offset.
        case Parse(String, Int32)
        // The query is valid but failed while executing.
        case Runtime(String)
    }

    ///
    /// Returns a one-line, human-readable description of `e`.
    ///
    pub def message(e: SqlError): String = match e {
        case SqlError.Io(ioe)         => "I/O error: ${ioe}"
        case SqlError.Corrupt(msg)     => "corrupt database: ${msg}"
        case SqlError.Unsupported(msg) => "unsupported: ${msg}"
        case SqlError.Parse(msg, pos)  => "parse error at ${pos}: ${msg}"
        case SqlError.Runtime(msg)     => "runtime error: ${msg}"
    }

}
