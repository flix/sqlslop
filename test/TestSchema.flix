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
