use SqlSlop.Fail
use SqlSlop.SqlError.SqlError
use SqlSlop.Sql.Lexer
use SqlSlop.Sql.Token.Token

def lex(sql: String): Result[SqlError, List[Token]] =
    Fail.toResult(() -> Lexer.tokenize(sql)) |> Result.map(v -> Vector.toList(Vector.map(s -> s#token, v)))

@Test
def lexerWordsAndSymbols(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Token.Word("SELECT") :: Token.Sym("*") :: Token.Word("from") :: Token.Word("t_1") ::
        Token.Word("where") :: Token.Word("a") :: Token.Sym("<=") :: Token.IntLit(10i64) :: Token.Sym(";") :: Token.Eof :: Nil),
        lex("SELECT * from t_1 where a<=10;"))

@Test
def lexerNumbers(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Token.IntLit(42i64) :: Token.RealLit(1.5f64) :: Token.RealLit(0.5f64) :: Token.RealLit(1.0e10f64) ::
        Token.RealLit(2.0f64) :: Token.IntLit(255i64) :: Token.RealLit(9.223372036854775808e18f64) :: Token.Eof :: Nil),
        lex("42 1.5 .5 1e10 2. 0xFF 9223372036854775808"))

@Test
def lexerStringsWithEscapedQuotes(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Token.StrLit("it's") :: Token.StrLit("") :: Token.StrLit("a'b'c") :: Token.Eof :: Nil),
        lex("'it''s' '' 'a''b''c'"))

@Test
def lexerQuotedIdentifiers(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Token.Quoted("Track Id") :: Token.Quoted("sel\"ect") :: Token.Quoted("x y") :: Token.Quoted("from") :: Token.Eof :: Nil),
        lex("[Track Id] \"sel\"\"ect\" `x y` \"from\""))

@Test
def lexerBlobLiteral(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Token.BlobLit(Vector#{0i8, -1i8}) :: Token.Eof :: Nil), lex("X'00ff'"));
    Assert.assertEq(expected = Ok(Token.BlobLit(Vector#{}) :: Token.Eof :: Nil), lex("x''"));
    Assert.assertTrue(Result.isErr(lex("X'abc'")));
    Assert.assertTrue(Result.isErr(lex("X'zz'")))

@Test
def lexerComments(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Token.Word("a") :: Token.Word("b") :: Token.Word("c") :: Token.Eof :: Nil),
        lex("a -- comment\n b /* block\n comment */ c"))

@Test
def lexerTwoCharOperators(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Token.Sym("||") :: Token.Sym("<>") :: Token.Sym("!=") :: Token.Sym("==") :: Token.Sym(">=") :: Token.Sym("<") :: Token.Sym("=") :: Token.Eof :: Nil),
        lex("|| <> != == >= < ="))

@Test
def lexerPositions(): Unit \ Assert =
    match Fail.toResult(() -> Lexer.tokenize("ab  'x' 12")) {
        case Ok(v)  => Assert.assertEq(expected = 0 :: 4 :: 8 :: 10 :: Nil, Vector.toList(Vector.map(s -> s#pos, v)))
        case Err(e) => Assert.fail(SqlError.message(e))
    }

@Test
def lexerErrorsCarryPositions(): Unit \ Assert =
    match lex("a = 'unterminated") {
        case Err(SqlError.Parse(msg, pos)) =>
            Assert.assertEq(expected = 4, pos);
            Assert.assertTrue(String.contains(substr = "unterminated", msg))
        case other => Assert.fail("expected Parse error, got ${other}")
    };
    match lex("a /* never closed") {
        case Err(SqlError.Parse(_, pos)) => Assert.assertEq(expected = 2, pos)
        case other => Assert.fail("expected Parse error, got ${other}")
    };
    match lex("a ? b") {
        case Err(SqlError.Parse(_, pos)) => Assert.assertEq(expected = 2, pos)
        case other => Assert.fail("expected Parse error, got ${other}")
    }

@Test
def lexerUnicodeIdentifiers(): Unit \ Assert =
    Assert.assertEq(expected = Ok(Token.Word("Antônio") :: Token.StrLit("Jobim é") :: Token.Eof :: Nil), lex("Antônio 'Jobim é'"))
