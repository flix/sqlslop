///
/// The `Fail` effect aborts the current computation with an `SqlError`.
///
/// Internal code performs `Fail.fail(e)` instead of threading `Result`
/// through every function; `toResult` handles the effect at the API
/// boundary.
///
pub mod SqlSlop.Fail {

    use SqlSlop.SqlError.SqlError

    pub eff Fail {
        def fail(e: SqlError): Void
    }

    ///
    /// Handles `Fail` by turning the outcome of `f` into a `Result`.
    ///
    pub def toResult(f: Unit -> a \ ef): Result[SqlError, a] \ (ef - Fail) =
        run {
            Ok(f())
        } with handler Fail {
            def fail(e, _k) = Err(e)
        }

    ///
    /// Fails with `SqlError.Corrupt(msg)`.
    ///
    pub def corrupt(msg: String): Void \ Fail = Fail.fail(SqlError.Corrupt(msg))

    ///
    /// Fails with `SqlError.Unsupported(msg)`.
    ///
    pub def unsupported(msg: String): Void \ Fail = Fail.fail(SqlError.Unsupported(msg))

}
