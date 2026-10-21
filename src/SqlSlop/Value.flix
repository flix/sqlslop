///
/// A SQL value in one of SQLite's five storage classes.
///
pub mod SqlSlop.Value {

    pub enum Value with Eq, Order, ToString {
        case Null
        case Integer(Int64)
        case Real(Float64)
        case Text(String)
        case Blob(Vector[Int8])
    }

    ///
    /// Renders `v` the way the `sqlite3` shell would: `NULL`, `42`, `0.99`,
    /// `'text'` with quotes doubled, or `X'0001'`.
    ///
    pub def show(v: Value): String = match v {
        case Value.Null       => "NULL"
        case Value.Integer(i) => "${i}"
        case Value.Real(r)    => "${r}"
        case Value.Text(s)    => "'${String.replace(src = "'", dst = "''", s)}'"
        case Value.Blob(b)    => "X'${Util.Codec.encodeHex(b)}'"
    }

    ///
    /// Returns the value of `typeof(v)`.
    ///
    pub def typeName(v: Value): String = match v {
        case Value.Null       => "null"
        case Value.Integer(_) => "integer"
        case Value.Real(_)    => "real"
        case Value.Text(_)    => "text"
        case Value.Blob(_)    => "blob"
    }

}
