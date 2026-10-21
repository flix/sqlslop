///
/// The `sqlslop` command line.
///
/// ```
/// sqlslop info <db>            print the database header
/// sqlslop tables <db>          list the tables
/// sqlslop schema <db> [name]   print CREATE statements
/// sqlslop <db> "<sql>"         run one SELECT and print the rows
/// sqlslop explain <db> "<sql>" print the access plan of a SELECT
/// sqlslop --version
/// sqlslop --help
/// ```
///
pub mod SqlSlop.Cli {

    use Fs.FileRead
    use Sys.Console
    use Sys.Exit
    use SqlSlop.Eval
    use SqlSlop.Exec
    use SqlSlop.Fail
    use SqlSlop.Header
    use SqlSlop.Header.Header
    use SqlSlop.Pager
    use SqlSlop.Schema
    use SqlSlop.SqlError
    use SqlSlop.SqlError.SqlError
    use SqlSlop.Value.Value

    ///
    /// Runs the command line given by `args` (without the program name).
    ///
    pub def main(args: List[String]): Unit \ {Console, Exit, FileRead} = match args {
        case "info" :: path :: Nil => info(path)
        case "tables" :: path :: Nil => tables(path)
        case "schema" :: path :: Nil => schema(path, None)
        case "schema" :: path :: name :: Nil => schema(path, Some(name))
        case "explain" :: path :: sql :: Nil => explain(path, sql)
        case path :: sql :: Nil    => runQuery(path, sql)
        case "--version" :: Nil    => Console.println("sqlslop ${SqlSlop.version()}")
        case "--help" :: Nil       => Console.println(usage())
        case "-h" :: Nil           => Console.println(usage())
        case Nil                   => Console.println(usage())
        case _                     =>
            Console.eprintln("sqlslop: unrecognised arguments: ${String.intercalate(" ", args)}");
            Console.eprintln(usage());
            Exit.exit(2)
    }

    ///
    /// The usage text.
    ///
    pub def usage(): String =
        String.unlines(
            "usage: sqlslop info <db>            print the database header" ::
            "       sqlslop tables <db>          list the tables" ::
            "       sqlslop schema <db> [name]   print the CREATE statements, or those of one table" ::
            "       sqlslop <db> \"<sql>\"         run one SELECT statement" ::
            "       sqlslop explain <db> \"<sql>\" print the access plan of a SELECT" ::
            "       sqlslop --version" ::
            "       sqlslop --help" :: Nil)

    ///
    /// Prints the header of the database at `path`, exiting with status 1
    /// if it cannot be opened.
    ///
    def info(path: String): Unit \ {Console, Exit, FileRead} =
        let result = run {
            Pager.header()
        } with Pager.withCache
          with Pager.runWithFileRead(path)
          with Fail.toResult;
        match result {
            case Ok(h)  => Console.print(formatInfo(path, h))
            case Err(e) => fatal(path, e)
        }

    ///
    /// Prints the table names, one per line, sorted.
    ///
    def tables(path: String): Unit \ {Console, Exit, FileRead} =
        let result = run {
            Schema.load()
        } with Pager.withCache
          with Pager.runWithFileRead(path)
          with Fail.toResult;
        match result {
            case Ok(entries) =>
                Schema.tables(entries)
                    |> List.map(e -> e#name)
                    |> List.sort
                    |> List.forEach(name -> Console.println(name))
            case Err(e) => fatal(path, e)
        }

    ///
    /// Prints the CREATE statements of every entry, or of the table `name`
    /// and its indexes.
    ///
    def schema(path: String, name: Option[String]): Unit \ {Console, Exit, FileRead} =
        let result = run {
            Schema.load()
        } with Pager.withCache
          with Pager.runWithFileRead(path)
          with Fail.toResult;
        match result {
            case Err(e) => fatal(path, e)
            case Ok(entries) => match name {
                case None => printSql(entries)
                case Some(n) => match Schema.findTable(n, entries) {
                    case None    => fatal(path, SqlError.Runtime("no such table: ${n}"))
                    case Some(t) =>
                        printSql(List.filter(e -> String.toLowerCase(e#tblName) == String.toLowerCase(t#name), entries))
                }
            }
        }

    ///
    /// Runs one SELECT and prints the result as an aligned table.
    ///
    def runQuery(path: String, sql: String): Unit \ {Console, Exit, FileRead} =
        let result = run {
            Exec.runSql(sql)
        } with Pager.withCache
          with Pager.runWithFileRead(path)
          with Fail.toResult;
        match result {
            case Ok((columns, rows)) => Console.print(formatTable(columns, rows))
            case Err(e)              => fatal(path, e)
        }

    ///
    /// Prints the operators of a SELECT and the access path of each table.
    ///
    def explain(path: String, sql: String): Unit \ {Console, Exit, FileRead} =
        let result = run {
            let stmt = SqlSlop.Sql.Parser.parseSelect(sql);
            SqlSlop.Plan.explain(SqlSlop.Plan.plan(stmt, Schema.load()))
        } with Pager.withCache
          with Pager.runWithFileRead(path)
          with Fail.toResult;
        match result {
            case Ok(text) => Console.print(text)
            case Err(e)   => fatal(path, e)
        }

    ///
    /// Renders rows as a table with a header and a rule, NULL shown as empty.
    ///
    pub def formatTable(columns: Vector[String], rows: List[Vector[Value]]): String =
        let cell = v -> match v {
            case Value.Null    => ""
            case Value.Blob(_) => SqlSlop.Value.show(v)
            case _             => Option.getWithDefault("", Eval.toText(v))
        };
        let texts = List.map(r -> Vector.map(cell, r), rows);
        let widths = List.foldLeft((ws, r) -> Vector.mapWithIndex((i, w) -> Int32.max(w, String.length(Vector.get(i, r))), ws),
            Vector.map(String.length, columns), texts);
        let line = r -> Vector.mapWithIndex((i, c) -> String.padRight(Vector.get(i, widths), ' ', c), r) |> Vector.toList |> String.intercalate("  ") |> String.trimRight;
        let header = line(columns);
        let rule = Vector.map(w -> String.repeat(w, "-"), widths) |> Vector.toList |> String.intercalate("  ");
        String.unlines(header :: rule :: List.map(line, texts))

    def printSql(entries: List[Schema.Entry]): Unit \ Console =
        List.forEach(e -> match e#sql {
            case Some(sql) => Console.println("${sql};")
            case None      => ()
        }, entries)

    def fatal(path: String, e: SqlError): Unit \ {Console, Exit} =
        Console.eprintln("sqlslop: ${path}: ${SqlError.message(e)}");
        Exit.exit(1)

    ///
    /// Renders the header fields as aligned `name: value` lines.
    ///
    pub def formatInfo(path: String, h: Header): String =
        let journal = if (h#readVersion == 2 or h#writeVersion == 2) "WAL" else "rollback journal";
        let autoVacuum =
            if (h#largestRootPage == 0) "none"
            else if (h#incrementalVacuum != 0) "incremental"
            else "full";
        let fileSize = Int32.toInt64(h#pageCount) * Int32.toInt64(h#pageSize);
        let rows =
            ("file", path) ::
            ("file size", "${fileSize} bytes") ::
            ("page size", "${h#pageSize}") ::
            ("reserved bytes/page", "${h#reservedBytes}") ::
            ("usable bytes/page", "${Header.usableSize(h)}") ::
            ("page count", "${h#pageCount}") ::
            ("freelist pages", "${h#freelistCount}") ::
            ("freelist trunk page", "${h#firstFreelistTrunk}") ::
            ("text encoding", Header.encodingName(h#textEncoding)) ::
            ("file format", "write ${h#writeVersion} / read ${h#readVersion} (${journal})") ::
            ("schema cookie", "${h#schemaCookie}") ::
            ("schema format", "${h#schemaFormat}") ::
            ("user version", "${h#userVersion}") ::
            ("application id", "${h#applicationId}") ::
            ("change counter", "${h#changeCounter}") ::
            ("auto vacuum", autoVacuum) ::
            ("default cache size", "${h#defaultCacheSize}") ::
            ("written by sqlite", Header.sqliteVersionString(h#sqliteVersion)) :: Nil;
        let width = List.foldLeft((acc, r) -> Int32.max(acc, String.length(fst(r))), 0, rows);
        rows
            |> List.map(r -> "${String.padRight(width, ' ', fst(r))}  ${snd(r)}\n")
            |> List.join("")

}
