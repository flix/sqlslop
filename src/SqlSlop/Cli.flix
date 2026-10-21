///
/// The `sqlslop` command line.
///
/// ```
/// sqlslop info <db>      print the database header
/// sqlslop --version
/// sqlslop --help
/// ```
///
pub mod SqlSlop.Cli {

    use Fs.FileRead
    use Sys.Console
    use Sys.Exit
    use SqlSlop.Fail
    use SqlSlop.Header
    use SqlSlop.Header.Header
    use SqlSlop.Pager
    use SqlSlop.SqlError

    ///
    /// Runs the command line given by `args` (without the program name).
    ///
    pub def main(args: List[String]): Unit \ {Console, Exit, FileRead} = match args {
        case "info" :: path :: Nil => info(path)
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
            "usage: sqlslop info <db>      print the database header" ::
            "       sqlslop --version" ::
            "       sqlslop --help" :: Nil)

    ///
    /// Prints the header of the database at `path`, exiting with status 1
    /// if it cannot be opened.
    ///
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
