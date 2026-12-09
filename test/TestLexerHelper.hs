import Lexer 
import Error (Error(..), addError) -- if we import Lexer, does it also import Error, Position and Token? to find out later
import Position (Position(..))
import Token (Token(..), TokenKind(..))

-- Helper Functions 

lexString :: String -> Lexer 
lexString input = Lexer.readTokens . Lexer.init -- return the full lexer to inspect errors (if any)

makeToken :: TokenKind -> String -> Position -> Token 
makeToken kind lexeme line col = Token { kind, lexeme, Position (line col) }

expectTokens :: String -> [Token] -> Expectation 
expectTokens input expected = 
    Lexer.tokens (lexString input) `shouldBe` expected 

expectErrors :: String -> Int -> Expectation
expectErrors input n = 
    length (Lexer.errors (lexString input)) 'shouldBe` n

-- Shortcut Constructors

makeIdentifierToken :: String -> Position -> Token
makeIdentifierToken str line col = makeToken (Token.Identifier str) str Position (line col)

makeIntLiteralToken :: Int -> String -> Position -> Token 
makeIntLiteralToken num lexeme line col = makeToken (Token.IntLiteral num) lexeme Position (line col)

makeFloatLiteralToken :: Double -> String -> Position -> Token 
makeFloatLiteralToken num lexeme line col = makeToken (Token.FloatLiteral num) lexeme Position (line col)

makeCharLiteralToken :: Char -> Position -> Token 
makeCharLiteralToken char line col = makeToken (Token.CharLiteral char) [char] Position (line col)

makeStringLiteralToken :: String -> Position -> Token
makeStringLiteralToken str line col = makeToken (Token.StringLiteral str) str Position (line col)

makeTrueLiteralToken :: Position -> Token 
makeTrueLiteralToken line col = makeToken Token.True "true" Position (line col)

makeFalseLiteralToken :: Position -> Token 
makeFalseLiteralToken line col = makeToken Token.False "false" Position (line col)

makeAndToken :: Position -> Token 
makeAndToken line col = makeToken Token.And "and" Position (line col)

makeOrToken :: Position -> Token 
makeOrToken line col = makeToken Token.Or "or" Position (line col)

makeNotToken :: Position -> Token 
makeNotToken line col = makeToken Token.Not "not" Position (line col)

makeFunToken :: Position -> Token 
makeFunToken line col = makeToken Token.Fun "fun" Position (line col)

makeDoToken :: Position -> Token 
makeDoToken line col = makeToken Token.Do "do" Position (line col)

makeEndToken :: Position -> Token 
makeEndToken line col = makeToken Token.End "end" Position (line col)

makeVarToken :: Position -> Token 
makeVarToken line col = makeToken Token.Var "var" Position (line col)

makeIfToken :: Position -> Token 
makeIfToken line col = makeToken Token.If "if" Position (line col)

makeThenToken :: Position -> Token 
makeThenToken line col = makeToken Token.Then "then" Position (line col)

makeElseToken :: Position -> Token 
makeElseToken line col = makeToken Token.Else "else" Position (line col)v

makeWhileToken :: Position -> Token 
makeWhileToken line col = makeToken Token.While "while" Position (line col)

makeReturnToken :: Position -> Token 
makeReturnToken line col = makeToken Token.Return "return" Position (line col)

makeLeftParenToken :: Position -> Token 
makeLeftParenToken line col = makeToken Token.LeftParen "(" Position (line col)

makeRightParenToken :: Position -> Token 
makeRightParenToken line col = makeToken Token.RightParen ")" Position (line col)

makeCommaToken :: Position -> Token 
makeCommaToken line col = makeToken Token.Comma "," Position (line col)

makeHashToken :: Position -> Token 
makeHashToken line col = makeToken Token.Hash "#" Position (line col)

makeEqualEqualToken :: Position -> Token 
makeEqualEqualToken line col = makeToken Token.EqualEqual "==" Position (line col)

makeBangEqualToken :: Position -> Token 
makeBangEqualToken line col = makeToken Token.BangEqual "!=" Position (line col)

makeLessEqualToken :: Position -> Token 
makeLessEqualToken line col = makeToken Token.LessEqual "<=" Position (line col)

makeGreaterEqualToken :: Position -> Token 
makeGreaterEqualToken line col = makeToken Token.GreaterEqual ">=" Position (line col)

makeLessLessToken :: Position -> Token 
makeLessLessToken line col = makeToken Token.LessLess "<<" Position (line col)

makeGreaterGreaterToken :: Position -> Token 
makeGreaterGreaterToken line col = makeToken Token.GreaterGreater ">>" Position (line col)

makeLessToken :: Position -> Token 
makeLessToken line col = makeToken Token.Less "<" Position (line col)

makeGreaterToken :: Position -> Token 
makeGreaterToken line col = makeToken Token.Greater ">" Position (line col)

makePlusToken :: Position -> Token 
makePlusToken line col = makeToken Token.Plus "+" Position (line col)

makeMinusToken :: Position -> Token 
makeMinusToken line col = makeToken Token.Minus "-" Position (line col)

makeStarToken :: Position -> Token 
makeStarToken line col = makeToken Token.Star "*" Position (line col)

makeSlashToken :: Position -> Token 
makeSlashToken line col = makeToken Token.Slash "/" Position (line col)

makePercentToken :: Position -> Token 
makePercentToken line col = makeToken Token.Percent "%" Position (line col)

makeAmpToken :: Position -> Token 
makeAmpToken line col = makeToken Token.Amp "&" Position (line col)

makePipeToken :: Position -> Token 
makePipeToken line col = makeToken Token.Pipe "|" Position (line col)

makeCaretToken :: Position -> Token 
makeCaretToken line col = makeToken Token.Caret "^" Position (line col)

makeTildeToken :: Position -> Token 
makeTildeToken line col = makeToken Token.Tilde "~" Position (line col)

makeIllegalToken :: String -> Position -> Token 
makeIllegalToken lexeme line col = makeToken Token.Illegal lexeme Position (line col)

makeEofToken :: Position -> Token 
makeEofToken line col = makeToken Token.Eof "eof" Position (line col)

