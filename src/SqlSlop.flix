///
/// sqlslop: a read-only SQLite 3 engine written in pure Flix.
///
/// The layers live in the sub-modules, bottom to top:
/// `Bytes` (decoders), `Header` (100-byte file header), `Pager` (page
/// access as an effect), `Cli` (command line). See PLAN.md.
///
pub mod SqlSlop {

    ///
    /// The version reported by `sqlslop --version`.
    ///
    pub def version(): String = "0.1.0"

}
