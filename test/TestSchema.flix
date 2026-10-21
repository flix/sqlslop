use SqlSlop.Fail
use SqlSlop.Pager
use SqlSlop.Schema
use SqlSlop.SqlError.SqlError

@Test
def schemaTinyFixture(): Unit \ Assert =
    let result = run {
        Schema.load()
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    match result {
        case Err(e) => Assert.fail(SqlError.message(e))
        case Ok(entries) =>
            Assert.assertEq(expected = 1, List.length(entries));
            match entries {
                case e :: Nil =>
                    Assert.assertEq(expected = "table", e#kind);
                    Assert.assertEq(expected = "t", e#name);
                    Assert.assertEq(expected = "t", e#tblName);
                    Assert.assertEq(expected = 2, e#rootPage);
                    Assert.assertTrue(Option.exists(s -> String.startsWith(prefix = "CREATE TABLE t(", s), e#sql))
                case _ => Assert.fail("expected one entry")
            }
    }

@Test
def schemaFreelistFixtureHasOnlySurvivor(): Unit \ Assert =
    let result = run {
        Schema.load() |> Schema.tables |> List.map(e -> e#name)
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.freelist()))
      with Fail.toResult;
    Assert.assertEq(expected = Ok("keep" :: Nil), result)

@Test
def schemaFindTableIgnoresCase(): Unit \ Assert =
    let result = run {
        let entries = Schema.load();
        (Option.isEmpty(Schema.findTable("T", entries)), Option.isEmpty(Schema.findTable("nope", entries)))
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    Assert.assertEq(expected = Ok((false, true)), result)

@Test
def schemaTinyTableBinding(): Unit \ Assert =
    let result = run {
        match Schema.findTable("t", Schema.load()) {
            case Some(e) => Schema.tableInfo(e)
            case None    => Fail.corrupt("no table t")
        }
    } with Pager.runWithBytes(Fixtures.bytes(Fixtures.tiny()))
      with Fail.toResult;
    match result {
        case Err(e) => Assert.fail(SqlError.message(e))
        case Ok(t)  =>
            Assert.assertEq(expected = "t", t#name);
            Assert.assertEq(expected = 2, t#rootPage);
            Assert.assertEq(expected = Some(0), t#rowidAlias);
            Assert.assertEq(expected = Vector#{"id", "name", "score", "data", "flag"}, Vector.map(c -> c#name, t#columns));
            Assert.assertEq(expected = Vector#{Schema.Affinity.IntegerAffinity, Schema.Affinity.TextAffinity, Schema.Affinity.RealAffinity,
                Schema.Affinity.BlobAffinity, Schema.Affinity.IntegerAffinity}, Vector.map(c -> c#affinity, t#columns));
            Assert.assertEq(expected = Some(2), Schema.columnIndex("SCORE", t));
            Assert.assertEq(expected = None, Schema.columnIndex("nope", t))
    }

@Test
def schemaAffinityRules(): Unit \ Assert =
    let aff = s -> Schema.affinityOf(Some(s));
    Assert.assertEq(expected = Schema.Affinity.IntegerAffinity, aff("INT"));
    Assert.assertEq(expected = Schema.Affinity.IntegerAffinity, aff("BIGINT"));
    Assert.assertEq(expected = Schema.Affinity.IntegerAffinity, aff("UNSIGNED BIG INT"));
    Assert.assertEq(expected = Schema.Affinity.IntegerAffinity, aff("POINT"));         // contains INT, as SQLite documents
    Assert.assertEq(expected = Schema.Affinity.TextAffinity, aff("NVARCHAR(160)"));
    Assert.assertEq(expected = Schema.Affinity.TextAffinity, aff("CLOB"));
    Assert.assertEq(expected = Schema.Affinity.TextAffinity, aff("text"));
    Assert.assertEq(expected = Schema.Affinity.BlobAffinity, aff("BLOB"));
    Assert.assertEq(expected = Schema.Affinity.BlobAffinity, Schema.affinityOf(None));
    Assert.assertEq(expected = Schema.Affinity.RealAffinity, aff("REAL"));
    Assert.assertEq(expected = Schema.Affinity.RealAffinity, aff("DOUBLE PRECISION"));
    Assert.assertEq(expected = Schema.Affinity.RealAffinity, aff("FLOAT"));
    Assert.assertEq(expected = Schema.Affinity.NumericAffinity, aff("NUMERIC(10,2)"));
    Assert.assertEq(expected = Schema.Affinity.NumericAffinity, aff("DATETIME"));
    Assert.assertEq(expected = Schema.Affinity.NumericAffinity, aff("BOOLEAN"));
    Assert.assertEq(expected = Schema.Affinity.NumericAffinity, aff("STRING"))

///
/// Rowid-alias detection over hand-written CREATE statements, using a fake
/// schema entry (the root page does not matter here).
///
@Test
def schemaRowidAliasRules(): Unit \ Assert =
    let aliasOf = sql -> match Fail.toResult(() -> Schema.tableInfo({ kind = "table", name = "t", tblName = "t", rootPage = 2, sql = Some(sql) })) {
        case Ok(t)  => Ok(t#rowidAlias)
        case Err(e) => Err(SqlError.message(e))
    };
    Assert.assertEq(expected = Ok(Some(0)), aliasOf("CREATE TABLE t (id INTEGER PRIMARY KEY, x)"));
    Assert.assertEq(expected = Ok(Some(1)), aliasOf("CREATE TABLE t (x, id integer primary key autoincrement)"));
    Assert.assertEq(expected = Ok(Some(0)), aliasOf("CREATE TABLE t (id INTEGER NOT NULL, x, CONSTRAINT pk PRIMARY KEY (id))"));
    Assert.assertEq(expected = Ok(Some(0)), aliasOf("CREATE TABLE t (id INTEGER, PRIMARY KEY (id DESC))"));
    Assert.assertEq(expected = Ok(None), aliasOf("CREATE TABLE t (id INTEGER PRIMARY KEY DESC)"));
    Assert.assertEq(expected = Ok(None), aliasOf("CREATE TABLE t (id INT PRIMARY KEY)"));
    Assert.assertEq(expected = Ok(None), aliasOf("CREATE TABLE t (id TEXT PRIMARY KEY)"));
    Assert.assertEq(expected = Ok(None), aliasOf("CREATE TABLE t (a INTEGER, b INTEGER, PRIMARY KEY (a, b))"));
    Assert.assertEq(expected = Ok(None), aliasOf("CREATE TABLE t (a, b)"));
    // a WITHOUT ROWID table has no rowid to alias, even with an INTEGER PRIMARY KEY
    Assert.assertEq(expected = Ok(None), aliasOf("CREATE TABLE t (k TEXT PRIMARY KEY) WITHOUT ROWID"));
    Assert.assertEq(expected = Ok(None), aliasOf("CREATE TABLE t (id INTEGER PRIMARY KEY) WITHOUT ROWID"))
