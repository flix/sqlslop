use SqlSlop.Fail
use SqlSlop.SqlError.SqlError
use SqlSlop.Sql.Ast
use SqlSlop.Sql.Parser

def expr(sql: String): String = match Fail.toResult(() -> Parser.parseExpr(sql)) {
    case Ok(e)  => Ast.exprToSql(e)
    case Err(e) => "ERROR: ${SqlError.message(e)}"
}

def stmt(sql: String): String = match Fail.toResult(() -> Parser.parseStatement(sql)) {
    case Ok(s)  => Ast.stmtToSql(s)
    case Err(e) => "ERROR: ${SqlError.message(e)}"
}

def parseErrorPos(sql: String): Option[Int32] = match Fail.toResult(() -> Parser.parseStatement(sql)) {
    case Err(SqlError.Parse(_, pos)) => Some(pos)
    case _                           => None
}

@Test
def parserPrecedence(): Unit \ Assert =
    // || binds tighter than * in SQLite.
    Assert.assertEq(expected = "(a OR (b AND (NOT (c = (1 + (2 * (3 || 'x')))))))", expr("a or b and not c = 1 + 2 * 3 || 'x'"));
    Assert.assertEq(expected = "((1 - 2) - 3)", expr("1 - 2 - 3"));
    Assert.assertEq(expected = "(1 - (2 * 3))", expr("1 - 2 * 3"));
    Assert.assertEq(expected = "((1 < 2) = (3 >= 4))", expr("1 < 2 = 3 >= 4"));
    Assert.assertEq(expected = "((-a) * b)", expr("-a * b"));
    Assert.assertEq(expected = "((a || b) * c)", expr("a || b * c"));
    Assert.assertEq(expected = "(((a % b) / c) * d)", expr("a % b / c * d"));
    Assert.assertEq(expected = "((a + b) * c)", expr("(a + b) * c"))

@Test
def parserLiterals(): Unit \ Assert =
    Assert.assertEq(expected = "NULL", expr("null"));
    Assert.assertEq(expected = "'it''s'", expr("'it''s'"));
    Assert.assertEq(expected = "X'0aff'", expr("x'0AFF'"));
    Assert.assertEq(expected = "1.5", expr("1.5"));
    Assert.assertEq(expected = "(-7)", expr("-7"))

@Test
def parserColumnsAndCalls(): Unit \ Assert =
    Assert.assertEq(expected = "t.c", expr("t.c"));
    Assert.assertEq(expected = "\"Track Id\"", expr("[Track Id]"));
    Assert.assertEq(expected = "\"select\".\"from\"", expr("\"select\".\"from\""));
    Assert.assertEq(expected = "COUNT(*)", expr("COUNT(*)"));  // spelling kept
    Assert.assertEq(expected = "count(DISTINCT x)", expr("count(distinct x)"));
    Assert.assertEq(expected = "SubStr(name, 1, (n + 1))", expr("SubStr(name, 1, n+1)"));
    Assert.assertEq(expected = "random()", expr("random()"))

@Test
def parserComparisonForms(): Unit \ Assert =
    Assert.assertEq(expected = "(a IS NULL)", expr("a is null"));
    Assert.assertEq(expected = "(a IS NOT NULL)", expr("a is not null"));
    Assert.assertEq(expected = "(a IS NOT NULL)", expr("a not null"));
    Assert.assertEq(expected = "(a IS NULL)", expr("a isnull"));
    Assert.assertEq(expected = "(a IS NOT NULL)", expr("a notnull"));
    Assert.assertEq(expected = "(a IS b)", expr("a is b"));
    Assert.assertEq(expected = "(a != b)", expr("a <> b"));
    Assert.assertEq(expected = "(a = b)", expr("a == b"));
    Assert.assertEq(expected = "(a IN (1, 2, 3))", expr("a in (1,2,3)"));
    Assert.assertEq(expected = "(a NOT IN ())", expr("a not in ()"));
    Assert.assertEq(expected = "(name LIKE '%x%')", expr("name like '%x%'"));
    Assert.assertEq(expected = "(name NOT LIKE 'a\\%' ESCAPE '\\')", expr("name not like 'a\\%' escape '\\'"));
    Assert.assertEq(expected = "(x BETWEEN 1 AND (2 + 3))", expr("x between 1 and 2 + 3"));
    Assert.assertEq(expected = "((x NOT BETWEEN 1 AND 2) AND y)", expr("x not between 1 and 2 and y"));
    Assert.assertEq(expected = "(NOT (a = 1))", expr("not a = 1"))

@Test
def parserCaseAndCast(): Unit \ Assert =
    Assert.assertEq(expected = "CASE WHEN (a > 1) THEN 'big' WHEN (a > 0) THEN 'small' ELSE 'none' END",
        expr("case when a > 1 then 'big' when a > 0 then 'small' else 'none' end"));
    Assert.assertEq(expected = "CASE x WHEN 1 THEN 'one' END", expr("CASE x WHEN 1 THEN 'one' END"));
    // Type names are kept as written, as SQLite does.
    Assert.assertEq(expected = "CAST(a AS integer)", expr("cast(a as integer)"));
    Assert.assertEq(expected = "CAST(a AS varchar(10))", expr("CAST(a AS varchar(10))"));
    Assert.assertEq(expected = "CAST((1 + 2) AS double precision)", expr("CAST(1+2 AS double precision)"))

@Test
def parserSelectClauses(): Unit \ Assert =
    Assert.assertEq(expected = "SELECT *", stmt("select *"));
    Assert.assertEq(expected = "SELECT DISTINCT a, (b + 1) AS c, t.*, \"x y\" AS z FROM t",
        stmt("SELECT DISTINCT a, b+1 AS c, t.*, [x y] z FROM t"));
    Assert.assertEq(expected = "SELECT * FROM t AS a WHERE (a.x = 1) GROUP BY a.y, a.z HAVING (count(*) > 1) ORDER BY a.y ASC, a.z DESC LIMIT 10 OFFSET 5",
        stmt("select * from t a where a.x = 1 group by a.y, a.z having count(*) > 1 order by a.y, a.z desc limit 10 offset 5;"));
    Assert.assertEq(expected = "SELECT * FROM t LIMIT 3 OFFSET 7", stmt("select * from t limit 7, 3"))

@Test
def parserJoins(): Unit \ Assert =
    Assert.assertEq(expected = "SELECT * FROM a JOIN b ON (a.id = b.id) LEFT JOIN c AS cc ON (b.id = cc.id) CROSS JOIN d JOIN e",
        stmt("select * from a inner join b on a.id = b.id left outer join c cc on b.id = cc.id cross join d join e"));
    Assert.assertEq(expected = "SELECT * FROM a CROSS JOIN b WHERE (a.x = b.x)", stmt("select * from a, b where a.x = b.x"));
    Assert.assertEq(expected = "SELECT * FROM a NATURAL JOIN b", stmt("select * from a natural join b"));
    Assert.assertEq(expected = "SELECT * FROM a NATURAL LEFT JOIN b", stmt("select * from a natural left outer join b"));
    Assert.assertEq(expected = "SELECT * FROM a JOIN b USING (id, x)", stmt("select * from a join b using (id, x)"));
    Assert.assertTrue(String.startsWith(prefix = "ERROR", stmt("select * from a natural join b on a.id = b.id")));
    Assert.assertTrue(String.startsWith(prefix = "ERROR", stmt("select * from a join b on a.id = b.id using (id)")))

@Test
def parserWindows(): Unit \ Assert =
    Assert.assertEq(expected = "row_number() OVER (PARTITION BY g ORDER BY x ASC)", expr("row_number() over (partition by g order by x)"));
    Assert.assertEq(expected = "sum(v) OVER (ORDER BY x DESC NULLS LAST ROWS BETWEEN 1 PRECEDING AND CURRENT ROW)", expr("sum(v) over (order by x desc nulls last rows 1 preceding)"));
    Assert.assertEq(expected = "count(*) OVER ()", expr("count(*) over ()"));
    Assert.assertEq(expected = "max(v) OVER (w ROWS BETWEEN UNBOUNDED PRECEDING AND UNBOUNDED FOLLOWING)", expr("max(v) over (w rows between unbounded preceding and unbounded following)"));
    Assert.assertEq(expected = "min(v) OVER (w)", expr("min(v) over w"));
    Assert.assertEq(expected = "SELECT x, rank() OVER (w) FROM t WINDOW w AS (PARTITION BY g ORDER BY x ASC) ORDER BY x ASC", stmt("select x, rank() over w from t window w as (partition by g order by x) order by x"));
    Assert.assertTrue(String.startsWith(prefix = "ERROR", stmt("select count(*) filter (where x > 1) from t")));
    Assert.assertTrue(String.startsWith(prefix = "ERROR", stmt("select sum(v) over (order by x groups 1 preceding) from t")))

@Test
def parserCollateGlobNulls(): Unit \ Assert =
    Assert.assertEq(expected = "(a = ('b' COLLATE NOCASE))", expr("a = 'b' COLLATE NOCASE"));
    Assert.assertEq(expected = "((a COLLATE nocase) = 'b')", expr("a collate nocase = 'b'"));
    Assert.assertEq(expected = "(a GLOB 'x*')", expr("a glob 'x*'"));
    Assert.assertEq(expected = "(a NOT GLOB 'x*')", expr("a not glob 'x*'"));
    Assert.assertEq(expected = "(a IS NOT b)", expr("a is distinct from b"));
    Assert.assertEq(expected = "(a IS b)", expr("a is not distinct from b"));
    Assert.assertEq(expected = "SELECT * FROM t ORDER BY a ASC NULLS LAST, b DESC NULLS FIRST, c ASC", stmt("select * from t order by a nulls last, b desc nulls first, c"));
    Assert.assertTrue(String.startsWith(prefix = "ERROR", stmt("select * from t order by a nulls")))

@Test
def parserCtes(): Unit \ Assert =
    Assert.assertEq(expected = "WITH t AS (SELECT 1 AS x) SELECT x FROM t", stmt("with t as (select 1 as x) select x from t"));
    Assert.assertEq(expected = "WITH RECURSIVE n (x) AS (SELECT 1 UNION ALL SELECT (x + 1) FROM n WHERE (x < 5)) SELECT x FROM n ORDER BY x ASC",
        stmt("WITH RECURSIVE n(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM n WHERE x < 5) SELECT x FROM n ORDER BY x"));
    Assert.assertEq(expected = "WITH a AS (SELECT 1), b AS (SELECT * FROM a) SELECT * FROM b", stmt("with a as (select 1), b as (select * from a) select * from b"));
    Assert.assertEq(expected = "SELECT * FROM (WITH t AS (SELECT 2) SELECT * FROM t) AS d", stmt("select * from (with t as (select 2) select * from t) d"));
    Assert.assertTrue(String.startsWith(prefix = "ERROR", stmt("with t select 1")))

@Test
def parserCompoundsAndValues(): Unit \ Assert =
    Assert.assertEq(expected = "SELECT 1 UNION ALL SELECT 2 EXCEPT SELECT 3 ORDER BY 1 ASC LIMIT 5", stmt("select 1 union all select 2 except select 3 order by 1 limit 5"));
    Assert.assertEq(expected = "SELECT a FROM t INTERSECT SELECT b FROM u WHERE (b > 1)", stmt("select a from t intersect select b from u where b > 1"));
    Assert.assertEq(expected = "SELECT 1 AS column1, 'a' AS column2 UNION ALL SELECT 2 AS column1, 'b' AS column2", stmt("VALUES (1, 'a'), (2, 'b')"));
    Assert.assertEq(expected = "SELECT * FROM (SELECT 1 AS column1 UNION ALL SELECT 2 AS column1) AS v", stmt("select * from (values (1), (2)) v"));
    Assert.assertEq(expected = "SELECT * FROM a RIGHT JOIN b ON (a.id = b.id) FULL JOIN c USING (id)", stmt("select * from a right outer join b on a.id = b.id full join c using (id)"));
    Assert.assertTrue(String.startsWith(prefix = "ERROR", stmt("values (1, 2), (3)")));
    Assert.assertTrue(String.startsWith(prefix = "ERROR", stmt("select 1 order by 1 union select 2")))

@Test
def parserSubqueryExpressions(): Unit \ Assert =
    Assert.assertEq(expected = "(a IN (SELECT x FROM t))", expr("a in (select x from t)"));
    Assert.assertEq(expected = "(a NOT IN (SELECT x FROM t WHERE (y = 1)))", expr("a not in (select x from t where y = 1)"));
    Assert.assertEq(expected = "EXISTS (SELECT 1)", expr("exists (select 1)"));
    Assert.assertEq(expected = "NOT EXISTS (SELECT 1)", expr("not exists (select 1)"));
    Assert.assertEq(expected = "(NOT EXISTS (SELECT 1))", expr("not (exists (select 1))"));
    Assert.assertEq(expected = "((SELECT 1) + 1)", expr("(select 1) + 1"));
    Assert.assertEq(expected = "(x = (SELECT max(y) FROM t))", expr("x = (select max(y) from t)"));
    Assert.assertEq(expected = "SELECT (SELECT 1) AS one FROM t WHERE EXISTS (SELECT 1 FROM u WHERE (u.id = t.id))",
        stmt("select (select 1) as one from t where exists (select 1 from u where u.id = t.id)"))

@Test
def parserDerivedTablesAndViews(): Unit \ Assert =
    Assert.assertEq(expected = "SELECT d.x FROM (SELECT 1 AS x) AS d", stmt("select d.x from (select 1 as x) d"));
    Assert.assertEq(expected = "SELECT * FROM (SELECT * FROM t WHERE (a = 1)) JOIN (SELECT b FROM u) AS v ON (v.b = a)",
        stmt("select * from (select * from t where a = 1) join (select b from u) as v on v.b = a"));
    Assert.assertEq(expected = "CREATE VIEW v (x, y) AS SELECT a, b FROM t", stmt("CREATE VIEW v(x, y) as select a, b from t"));
    Assert.assertEq(expected = "CREATE VIEW w AS SELECT * FROM v WHERE (x = 1)", stmt("create temp view if not exists main.w as select * from v where x = 1"));
    Assert.assertTrue(String.startsWith(prefix = "ERROR", stmt("select * from (t)")))

@Test
def parserErrorsCarryPositions(): Unit \ Assert =
    Assert.assertEq(expected = Some(9), parseErrorPos("select * frm t"));
    Assert.assertEq(expected = Some(21), parseErrorPos("select * from t where"));  // at end of input
    Assert.assertEq(expected = Some(0), parseErrorPos("delete from t"));
    Assert.assertEq(expected = Some(9), parseErrorPos("select 1 2 3"));
    Assert.assertEq(expected = Some(13), parseErrorPos("select (1 + 2"));  // at end of input
    Assert.assertEq(expected = Some(7), parseErrorPos("select from t"))

@Test
def parserCreateTableInline(): Unit \ Assert =
    Assert.assertEq(expected = "CREATE TABLE t (id INTEGER PRIMARY KEY, name TEXT NOT NULL, score REAL, data BLOB, flag INTEGER, untyped)",
        stmt("CREATE TABLE t(id INTEGER PRIMARY KEY, name TEXT NOT NULL, score REAL, data BLOB, flag INTEGER, untyped)"));
    Assert.assertEq(expected = "CREATE TABLE t (id integer PRIMARY KEY DESC)", stmt("create table if not exists main.t (id integer primary key desc autoincrement)"));
    Assert.assertEq(expected = "CREATE TABLE t (a int NOT NULL, b varchar(10) COLLATE NOCASE, c decimal(10,2), d unsigned big int, e)",
        stmt("CREATE TABLE t (a int NOT NULL DEFAULT -1, b varchar(10) DEFAULT 'x' COLLATE NOCASE UNIQUE, c decimal(10, 2) CHECK (c > 0), d unsigned big int DEFAULT (1+2), e REFERENCES u(id) ON DELETE CASCADE)"))

@Test
def parserCreateTableTableConstraints(): Unit \ Assert =
    // Bracket-quoted names that are plain words print unquoted.
    Assert.assertEq(expected = "CREATE TABLE Album (AlbumId INTEGER NOT NULL, Title NVARCHAR(160) NOT NULL, ArtistId INTEGER NOT NULL, PRIMARY KEY (AlbumId))",
        stmt("CREATE TABLE [Album]\n(\n    [AlbumId] INTEGER  NOT NULL,\n    [Title] NVARCHAR(160)  NOT NULL,\n    [ArtistId] INTEGER  NOT NULL,\n    CONSTRAINT [PK_Album] PRIMARY KEY  ([AlbumId]),\n    FOREIGN KEY ([ArtistId]) REFERENCES [Artist] ([ArtistId]) \n\t\tON DELETE NO ACTION ON UPDATE NO ACTION\n)"));
    Assert.assertEq(expected = "CREATE TABLE pt (p INTEGER NOT NULL, t INTEGER NOT NULL, PRIMARY KEY (p, t))",
        stmt("CREATE TABLE pt (p INTEGER NOT NULL, t INTEGER NOT NULL, CONSTRAINT pk PRIMARY KEY (p ASC, t), UNIQUE (t, p) ON CONFLICT REPLACE, CHECK (p > 0), FOREIGN KEY (t) REFERENCES tr (id) MATCH SIMPLE NOT DEFERRABLE INITIALLY DEFERRED)"));
    Assert.assertEq(expected = "CREATE TABLE w (k TEXT, v, PRIMARY KEY (k)) WITHOUT ROWID",
        stmt("CREATE TABLE w (k TEXT, v, PRIMARY KEY (k)) WITHOUT ROWID, STRICT"))

@Test
def parserCreateIndex(): Unit \ Assert =
    Assert.assertEq(expected = "CREATE INDEX IFK_TrackAlbumId ON Track (AlbumId ASC)",
        stmt("CREATE INDEX [IFK_TrackAlbumId] ON [Track] ([AlbumId])"));
    // COLLATE binds tightest, so it attaches to the 1 here, as in SQLite
    Assert.assertEq(expected = "CREATE UNIQUE INDEX i ON t (a DESC, (b + (1 COLLATE nocase)) ASC) WHERE (a > 0)",
        stmt("create unique index if not exists i on t (a desc, b + 1 collate nocase asc) where a > 0"))

@Test
def parserRejectsUnsupportedStatements(): Unit \ Assert =
    Assert.assertTrue(String.startsWith(prefix = "ERROR", stmt("CREATE TRIGGER t AFTER INSERT ON x BEGIN SELECT 1; END")));
    Assert.assertTrue(String.startsWith(prefix = "ERROR", stmt("CREATE TABLE t AS SELECT 1")));
    Assert.assertTrue(String.startsWith(prefix = "ERROR", stmt("CREATE TABLE t (a INTEGER GENERATED ALWAYS AS (1))")));
    Assert.assertTrue(String.startsWith(prefix = "ERROR", stmt("select a match 'x*' from t")))
