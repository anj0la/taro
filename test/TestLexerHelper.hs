import Lexer 
import Error (Error(..), addError) -- if we import Lexer, does it also import Error, Position and Token? to find out later
import Position (Position(..))
import Token (Token(..), TokenKind(..))

-- Helper Functions 

lexString :: String -> Lexer 
lexString input = Lexer.readTokens (Lexer.init input) -- return the full lexer to inspect errors (if any)

makeToken :: TokenKind -> String -> Position -> Token 
makeToken kind lexeme pos = Token { kind, lexeme, pos }

-- Shortcut Constructors

makeIdentifierToken :: String -> Position -> Token
makeIdentifierToken str pos = makeToken (Token.Identifier str) str pos

makeIntLiteralToken :: Int -> String -> Position -> Token 
makeIntLiteralToken num lexeme pos = makeToken (Token.IntLiteral num) lexeme pos

makeFloatLiteralToken :: Double -> String -> Position -> Token 
makeFloatLiteralToken num lexeme pos = makeToken (Token.FloatLiteral num) lexeme pos

makeCharLiteralToken :: Char -> Position -> Token 
makeCharLiteralToken char pos = makeToken (Token.CharLiteral char) [char] pos 

makeStringLiteralToken :: String -> Position -> Token
makeStringLiteralToken str pos = makeToken (Token.StringLiteral str) str pos 

makeTrueLiteralToken :: Position -> Token 
makeTrueLiteralToken pos = makeToken Token.True "true" pos 

makeFalseLiteralToken :: Position -> Token 
makeFalseLiteralToken pos = makeToken Token.False "false" pos 

makeAndToken :: Position -> Token 
makeAndToken pos = makeToken Token.And "and" pos

makeOrToken :: Position -> Token 
makeOrToken pos = makeToken Token.Or "or" pos

makeNotToken :: Position -> Token 
makeNotToken pos = makeToken Token.Not "not" pos

makeFunToken :: Position -> Token 
makeFunToken pos = makeToken Token.Fun "fun" pos

makeDoToken :: Position -> Token 
makeDoToken pos = makeToken Token.Do "do" pos

makeEndToken :: Position -> Token 
makeEndToken pos = makeToken Token.End "end" pos

makeVarToken :: Position -> Token 
makeVarToken pos = makeToken Token.Var "var" pos

makeIfToken :: Position -> Token 
makeIfToken pos = makeToken Token.If "if" pos

makeThenToken :: Position -> Token 
makeThenToken pos = makeToken Token.Then "then" pos

makeElseToken :: Position -> Token 
makeElseToken pos = makeToken Token.Else "else" pos

makeWhileToken :: Position -> Token 
makeWhileToken pos = makeToken Token.While "while" pos

makeReturnToken :: Position -> Token 
makeReturnToken pos = makeToken Token.Return "return" pos

makeLeftParenToken :: Position -> Token 
makeLeftParenToken pos = makeToken Token.LeftParen "(" pos

makeRightParenToken :: Position -> Token 
makeRightParenToken pos = makeToken Token.RightParen ")" pos

makeCommaToken :: Position -> Token 
makeCommaToken pos = makeToken Token.Comma "," pos

makeHashToken :: Position -> Token 
makeHashToken pos = makeToken Token.Hash "#" pos

makeEqualEqualToken :: Position -> Token 
makeEqualEqualToken pos = makeToken Token.EqualEqual "==" pos

makeBangEqualToken :: Position -> Token 
makeBangEqualToken pos = makeToken Token.BangEqual "!=" pos

makeLessEqualToken :: Position -> Token 
makeLessEqualToken pos = makeToken Token.LessEqual "<=" pos

makeGreaterEqualToken :: Position -> Token 
makeGreaterEqualToken pos = makeToken Token.GreaterEqual ">=" pos

makeLessLessToken :: Position -> Token 
makeLessLessToken pos = makeToken Token.LessLess "<<" pos

makeGreaterGreaterToken :: Position -> Token 
makeGreaterGreaterToken pos = makeToken Token.GreaterGreater ">>" pos

makeLessToken :: Position -> Token 
makeLessToken pos = makeToken Token.Less "<" pos

makeGreaterToken :: Position -> Token 
makeGreaterToken pos = makeToken Token.Greater ">" pos

makePlusToken :: Position -> Token 
makePlusToken pos = makeToken Token.Plus "+" pos

makeMinusToken :: Position -> Token 
makeMinusToken pos = makeToken Token.Minus "-" pos

makeStarToken :: Position -> Token 
makeStarToken pos = makeToken Token.Star "*" pos

makeSlashToken :: Position -> Token 
makeSlashToken pos = makeToken Token.Slash "/" pos

makePercentToken :: Position -> Token 
makePercentToken pos = makeToken Token.Percent "%" pos

makeAmpToken :: Position -> Token 
makeAmpToken pos = makeToken Token.Amp "&" pos

makePipeToken :: Position -> Token 
makePipeToken pos = makeToken Token.Pipe "|" pos

makeCaretToken :: Position -> Token 
makeCaretToken pos = makeToken Token.Caret "^" pos

makeTildeToken :: Position -> Token 
makeTildeToken pos = makeToken Token.Tilde "~" pos

makeIllegalToken :: String -> Position -> Token 
makeIllegalToken lexeme pos = makeToken Token.Illegal lexeme pos

makeEofToken :: Position -> Token 
makeEofToken pos = makeToken Token.Eof "eof" pos