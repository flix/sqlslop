///
/// The `sqlslop` command line.
///
/// ```
/// sqlslop [--format=table|csv|json] <db>            interactive session
/// sqlslop [--format=table|csv|json] <db> "<sql>"    run one SELECT
/// sqlslop info <db>                                  print the database header
/// sqlslop tables <db>                                list the tables
/// sqlslop schema <db> [table]                        print CREATE statements
/// sqlslop explain <db> "<sql>"                       print the access plan
/// sqlslop --help | --version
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
    use SqlSlop.Pager.Pager
    use SqlSlop.Plan
    use SqlSlop.Schema
    use SqlSlop.SqlError
    use SqlSlop.SqlError.SqlError
    use SqlSlop.Sql.Parser
    use SqlSlop.Value.Value

    pub enum Format with Eq, ToString {
        case Table
        case Csv
        case Json
    }

    ///
    /// Runs the command line given by `args` (without the program name).
    ///
    pub def main(args: List[String]): Unit \ {Console, Exit, FileRead} =
        match parseOptions(args, Format.Table) {
            case Err(msg) => usageError(msg)
            case Ok((format, rest)) => match rest {
                case "info" :: path :: Nil           => info(path)
                case "tables" :: path :: Nil         => withDb(path, () -> tables())
                case "schema" :: path :: Nil         => withDb(path, () -> schema(None))
                case "schema" :: path :: name :: Nil => withDb(path, () -> schema(Some(name)))
                case "explain" :: path :: sql :: Nil => withDb(path, () -> explain(sql))
                case "--version" :: Nil              => Console.println("sqlslop ${SqlSlop.version()}")
                case "--help" :: Nil                 => Console.println(usage())
                case "-h" :: Nil                     => Console.println(usage())
                case Nil                             => Console.println(usage())
                case path :: Nil                     => withDb(path, () -> repl(format))
                case path :: sql :: Nil              => if (withDb(path, () -> runStatement(sql, format))) () else Exit.exit(1)
                case _                               => usageError("unrecognised arguments: ${String.intercalate(" ", rest)}")
            }
        }

    ///
    /// Splits `--format=...` options from the positional arguments.
    ///
    def parseOptions(args: List[String], format: Format): Result[String, (Format, List[String])] = match args {
        case Nil => Ok((format, Nil))
        case a :: rest =>
            if (String.startsWith(prefix = "--format=", a)) match parseFormat(String.dropLeft(9, a)) {
                case Some(f) => parseOptions(rest, f)
                case None    => Err("unknown format '${String.dropLeft(9, a)}' (table, csv or json)")
            }
            else if (String.startsWith(prefix = "--", a) and a != "--help" and a != "--version") Err("unknown option ${a}")
            else Result.map(p -> (fst(p), a :: snd(p)), parseOptions(rest, format))
    }

    pub def parseFormat(s: String): Option[Format] = match String.toLowerCase(s) {
        case "table" => Some(Format.Table)
        case "csv"   => Some(Format.Csv)
        case "json"  => Some(Format.Json)
        case _       => None
    }

    ///
    /// The usage text.
    ///
    pub def usage(): String =
        String.unlines(
            "usage: sqlslop [--format=table|csv|json] <db>            interactive session" ::
            "       sqlslop [--format=table|csv|json] <db> \"<sql>\"    run one SELECT" ::
            "       sqlslop info <db>                                  print the database header" ::
            "       sqlslop tables <db>                                list the tables" ::
            "       sqlslop schema <db> [table]                        print the CREATE statements" ::
            "       sqlslop explain <db> \"<sql>\"                       print the access plan of a SELECT" ::
            "       sqlslop --version | --help" :: Nil)

    def usageError(msg: String): Unit \ {Console, Exit} =
        Console.eprintln("sqlslop: ${msg}");
        Console.eprintln(usage());
        Exit.exit(2)

    ///
    /// Opens the database once (with the page cache) and runs `f` in it;
    /// exits with status 1 if the file cannot be opened.
    ///
    def withDb(path: String, f: Unit -> a \ {Console, Pager}): a \ {Console, Exit, FileRead} =
        let result = run {
            f()
        } with Pager.withCache
          with Pager.runWithFileRead(path)
          with Fail.toResult;
        match result {
            case Ok(x)   => x
            case Err(e)  =>
                Console.eprintln("sqlslop: ${path}: ${SqlError.message(e)}");
                Exit.exit(1)
        }

    // ---- commands ------------------------------------------------------

    def info(path: String): Unit \ {Console, Exit, FileRead} =
        let result = run {
            Pager.header()
        } with Pager.runWithFileRead(path)
          with Fail.toResult;
        match result {
            case Ok(h)  => Console.print(formatInfo(path, h))
            case Err(e) =>
                Console.eprintln("sqlslop: ${path}: ${SqlError.message(e)}");
                Exit.exit(1)
        }

    ///
    /// Prints the table names, one per line, sorted.
    ///
    def tables(): Unit \ {Console, Pager} = match Fail.toResult(() -> Schema.load()) {
        case Ok(entries) =>
            Schema.tablesAndViews(entries)
                |> List.map(e -> e#name)
                |> List.sort
                |> List.forEach(name -> Console.println(name))
        case Err(e) => Console.eprintln("Error: ${SqlError.message(e)}")
    }

    ///
    /// Prints the index names with their tables, sorted, optionally for one table.
    ///
    def indexes(table: Option[String]): Unit \ {Console, Pager} = match Fail.toResult(() -> Schema.load()) {
        case Ok(entries) =>
            let wanted = Option.map(String.toLowerCase, table);
            Schema.indexes(entries)
                |> List.filter(e -> Option.forAll(t -> String.toLowerCase(e#tblName) == t, wanted))
                |> List.map(e -> "${e#name} (${e#tblName})")
                |> List.sort
                |> List.forEach(line -> Console.println(line))
        case Err(e) => Console.eprintln("Error: ${SqlError.message(e)}")
    }

    ///
    /// Prints the CREATE statements of every entry, or of the table `name`
    /// and its indexes.
    ///
    def schema(name: Option[String]): Unit \ {Console, Pager} = match Fail.toResult(() -> Schema.load()) {
        case Err(e) => Console.eprintln("Error: ${SqlError.message(e)}")
        case Ok(entries) => match name {
            case None => printSql(entries)
            case Some(n) => match Schema.findTable(n, entries) {
                case None    => Console.eprintln("Error: no such table: ${n}")
                case Some(t) => printSql(List.filter(e -> String.toLowerCase(e#tblName) == String.toLowerCase(t#name), entries))
            }
        }
    }

    def printSql(entries: List[Schema.Entry]): Unit \ Console =
        List.forEach(e -> match e#sql {
            case Some(sql) => Console.println("${sql};")
            case None      => ()
        }, entries)

    ///
    /// Prints the operators of a SELECT and the access path of each table.
    ///
    def explain(sql: String): Unit \ {Console, Pager} =
        match Fail.toResult(() -> Plan.explain(Plan.plan(Parser.parseSelect(sql), Schema.load()))) {
            case Ok(text) => Console.print(text)
            case Err(e)   => Console.eprint(SqlError.render(sql, e))
        }

    ///
    /// Runs one SELECT and prints the result in `format`; errors go to stderr
    /// with the offending position marked. Returns whether it succeeded.
    ///
    pub def runStatement(sql: String, format: Format): Bool \ {Console, Pager} =
        match Fail.toResult(() -> Exec.runSql(sql)) {
            case Ok((columns, rows)) => { Console.print(formatRows(format, columns, rows)); true }
            case Err(e)              => { Console.eprint(SqlError.render(sql, e)); false }
        }

    // ---- REPL ----------------------------------------------------------

    ///
    /// Reads statements until end of input or `.quit`. A statement ends at
    /// a line ending in `;`; dot-commands act immediately.
    ///
    pub def repl(format: Format): Unit \ {Console, Pager} =
        def loop(fmt, buffer) = {
            Console.print(if (String.isEmpty(buffer)) "sqlslop> " else "    ...> ");
            match Console.readln() {
                case None => Console.println("")
                case Some(line) =>
                    let trimmed = String.trim(line);
                    if (String.isEmpty(buffer) and String.startsWith(prefix = ".", trimmed)) {
                        match dotCommand(trimmed, fmt) {
                            case None       => ()
                            case Some(fmt1) => loop(fmt1, "")
                        }
                    }
                    else if (String.isEmpty(trimmed) and String.isEmpty(buffer)) loop(fmt, "")
                    else {
                        let sql = if (String.isEmpty(buffer)) line else buffer + "\n" + line;
                        if (String.endsWith(suffix = ";", trimmed)) {
                            let _ = runStatement(sql, fmt);
                            loop(fmt, "")
                        } else loop(fmt, sql)
                    }
            }
        };
        loop(format, "")

    ///
    /// Executes a dot-command; returns the format to continue with, or
    /// `None` to leave the session.
    ///
    def dotCommand(line: String, format: Format): Option[Format] \ {Console, Pager} =
        let words = String.split(regex = "\\s+", line);
        match words {
            case ".quit" :: _ => None
            case ".exit" :: _ => None
            case ".q" :: _ => None
            case ".help" :: _ => { Console.print(replHelp()); Some(format) }
            case ".tables" :: _ => { tables(); Some(format) }
            case ".indexes" :: Nil => { indexes(None); Some(format) }
            case ".indexes" :: t :: _ => { indexes(Some(t)); Some(format) }
            case ".schema" :: Nil => { schema(None); Some(format) }
            case ".schema" :: t :: _ => { schema(Some(t)); Some(format) }
            case ".explain" :: _ => { explain(String.trim(String.dropLeft(8, line))); Some(format) }
            case ".format" :: Nil => { Console.println("format: ${String.toLowerCase("${format}")}"); Some(format) }
            case ".format" :: f :: _ => match parseFormat(f) {
                case Some(fmt) => Some(fmt)
                case None => { Console.eprintln("Error: unknown format '${f}' (table, csv or json)"); Some(format) }
            }
            case ".mode" :: rest => dotCommand(".format " + String.intercalate(" ", rest), format)
            case other :: _ => { Console.eprintln("Error: unknown command ${other}; try .help"); Some(format) }
            case Nil => Some(format)
        }

    pub def replHelp(): String =
        String.unlines(
            ".tables            list the tables" ::
            ".indexes [table]   list the indexes" ::
            ".schema [table]    print CREATE statements" ::
            ".explain <sql>     print the access plan of a SELECT" ::
            ".format <fmt>      table, csv or json (also .mode)" ::
            ".help              this text" ::
            ".quit              leave (also end of input)" ::
            "Any other input is SQL; a statement ends with ';'." :: Nil)

    // ---- output formats -------------------------------------------------

    ///
    /// Renders rows in the chosen format.
    ///
    pub def formatRows(format: Format, columns: Vector[String], rows: List[Vector[Value]]): String = match format {
        case Format.Table => formatTable(columns, rows)
        case Format.Csv   => formatCsv(columns, rows)
        case Format.Json  => formatJson(columns, rows)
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

    ///
    /// Renders rows as CSV with a header line. Fields containing commas,
    /// quotes or line breaks are quoted; NULL is empty; blobs are `X'..'`.
    ///
    pub def formatCsv(columns: Vector[String], rows: List[Vector[Value]]): String =
        let field = s -> {
            let needsQuotes = String.contains(substr = ",", s) or String.contains(substr = "\"", s)
                or String.contains(substr = "\n", s) or String.contains(substr = "\r", s);
            if (needsQuotes) "\"${String.replace(src = "\"", dst = "\"\"", s)}\"" else s
        };
        let cell = v -> match v {
            case Value.Null    => ""
            case Value.Blob(_) => SqlSlop.Value.show(v)
            case _             => field(Option.getWithDefault("", Eval.toText(v)))
        };
        let line = cells -> Vector.toList(cells) |> String.intercalate(",");
        String.unlines(line(Vector.map(field, columns)) :: List.map(r -> line(Vector.map(cell, r)), rows))

    ///
    /// Renders rows as a JSON array of objects, one per line, keeping the
    /// column order. Blobs become hex strings.
    ///
    pub def formatJson(columns: Vector[String], rows: List[Vector[Value]]): String =
        let str = s -> ToString.toString(Util.Json.Json.JString(s));
        let cell = v -> match v {
            case Value.Null       => "null"
            case Value.Integer(i) => "${i}"
            case Value.Real(r)    => if (Float64.isFinite(r)) Float64.toString(r) else "null"
            case Value.Text(s)    => str(s)
            case Value.Blob(b)    => str(Util.Codec.encodeHex(b))
        };
        let object = r -> "{" + (Vector.toList(Vector.mapWithIndex((i, v) -> "${str(Vector.get(i, columns))}:${cell(v)}", r)) |> String.intercalate(",")) + "}";
        match rows {
            case Nil => "[]\n"
            case _   => "[" + String.intercalate(",\n", List.map(object, rows)) + "]\n"
        }

    ///
    /// Renders the header fields as aligned `name  value` lines.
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
