module Lexer (Lexer(..)) where

import Error
import Position
import Token

-- LEXER TYPE 

data Lexer = Lexer 
    { source :: String 
    , start :: Int 
    , curr :: Int
    , startPos :: Position
    , lexPos :: Position
    , tokens :: [Token]
    , reporter :: [Error]
    }

init :: String -> Lexer 
init src = Lexer { source = src, start = 0, curr = 0, startPos = Position 1 1, lexPos = Position 1 1, tokens = [], reporter = [] }

-- HELPER FUNCTIONS

isDigit :: Char -> Bool 
isDigit c = c >= '0' && c <= '9'

isHexDigit :: Char -> Bool
isHexDigit c = isDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

isBinaryDigit :: Char -> Bool 
isBinaryDigit c = c == '0' || c == '1'

isOctalDigit :: Char -> Bool 
isOctalDigit c = c >= '0' && c <= '7'

isAlpha :: Char -> Bool 
isAlpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

isAlnum :: Char -> Bool
isAlnum c = isAlpha c || isDigit c

isIdentiferStart :: Char -> Bool
isIdentiferStart c = isAlpha c || c == '_'

isIdentiferChar :: Char -> Bool
isIdentiferChar c = isIdentiferStart c || isDigit c

isSymbol :: Char -> Bool 
isSymbol c = (c >= '!' && c <= '/') || (c >= ':' && c <= '@') || (c >= '[' && c <= '`') || (c >= '{' && c <= '~')

isSpace :: Char -> Bool 
isSpace c = c == ' '

isPrintable :: Char -> Bool 
isPrintable c = isAlpha c || isDigit c || isSymbol c || isSpace c

peek :: String -> Maybe Char 
peek [] = Nothing 
peek (x : _) = Just x

peekNext :: String -> Maybe Char 
peekNext [] = Nothing 
peekNext (_ : x : _) = Just x 

updatePos :: Position -> Int -> Int -> Position 
updatePos oldPos newLine newCol = 
    oldPos 
        { line = newLine
        , col = newCol
        }

advance :: Lexer -> (Char, Lexer)
advance lexer = 
    let char = head (source lexer)
        oldPos = lexPos lexer
    in case char of
        '\n' -> (char, lexer 
                        { source = tail (source lexer) 
                        , curr = curr lexer + 1 -- for now, we'll keep this here, but we'll probs not need it
                        , lexPos = updatePos oldPos (line oldPos + 1) (1)
                        }) 
        '\t' -> (char, lexer 
                        { source = tail (source lexer)
                        , curr = curr lexer + 1
                        , lexPos = updatePos oldPos (line oldPos) (col oldPos + 4)
                        })
        '\r' -> (char, lexer 
                        { source = tail (source lexer)
                        , curr = curr lexer + 1
                        , lexPos = updatePos oldPos (line oldPos) (1)
                        }) 
        _ -> (char, lexer 
                        { source = tail (source lexer)
                        , curr = curr lexer + 1
                        , lexPos = updatePos oldPos (line oldPos) (col oldPos + 1)
                        })

bump :: Lexer -> Lexer -- only returns updated lexer state
bump lexer = 
    let oldPos = lexPos lexer 
    in lexer 
        { source = tail (source lexer)
        , curr = curr lexer + 1
        , lexPos = updatePos oldPos (line oldPos) (col oldPos + 1) 
        }

-- ADD TOKEN FUNCTIONS

addEofToken :: Lexer -> Lexer 
addEofToken lexer =
    let token = Token Eof "" (lexPos lexer)
    in lexer { tokens = token : (tokens lexer) }

addIllegalToken :: Lexer -> Lexer 
addIllegalToken lexer =
    let token = Token Illegal "illegal" (lexPos lexer) -- only issue is that you can't see the incorrect token, so idk...
    in lexer { tokens = token : (tokens lexer) }

addToken :: String -> TokenKind -> Lexer -> Lexer 
addToken lexeme kind lexer =
    let token = Token kind lexeme (lexPos lexer) 
    in lexer { tokens = token : (tokens lexer) }

addCharToken :: Char -> Lexer -> Lexer 
addCharToken char lexer =
    let token = Token (CharLiteral char) [char] (lexPos lexer) 
    in lexer { tokens = token : (tokens lexer) }

addStringToken :: String -> Lexer -> Lexer
addStringToken string lexer =
    let token = Token (StringLiteral string) string (lexPos lexer) 
    in lexer { tokens = token : (tokens lexer) }

addIntToken :: String -> Lexer -> Lexer 
addIntToken lexeme lexer = 
    let token = Token (IntLiteral (read lexeme :: Int)) lexeme (lexPos lexer) 
    in lexer { tokens = token : (tokens lexer) }
   
addFloatToken :: String -> Lexer -> Lexer 
addFloatToken lexeme lexer = 
    let token = Token (FloatLiteral (read lexeme :: Double)) lexeme (lexPos lexer) 
    in lexer { tokens = token : (tokens lexer) }
   
addIdentifierToken :: String -> Lexer -> Lexer
addIdentifierToken ident lexer =
    let token = Token (Identifier ident) ident (lexPos lexer) 
    in lexer { tokens = token : (tokens lexer) }

-- REPORT ERROR FUNCTIONS

addError :: Position -> String -> [Error] -> [Error]
addError pos msg rep =
    let err = Error pos msg
    in err : rep -- prepends error to the reporter

reportError :: String -> String -> Lexer -> Lexer 
reportError lexeme msg lexer =
    addToken lexeme Illegal (lexer { reporter = addError (lexPos lexer) msg (reporter lexer) })

-- READ FUNCTIONS 

readLineComment :: Lexer -> Lexer 
readLineComment lexer =
    case peek (source lexer) of 
        Nothing     -> lexer -- reached the end of the lexer
        Just '\n'   -> lexer 
        Just _      -> 
            let (_, lexer') = advance lexer 
            in readLineComment lexer'

resolveChar :: Char -> Lexer -> Either (String, Lexer) (Char, Lexer) -- Left = (String, Lexer), Right = (Char, Lexer)
resolveChar char lexer =
    case char of 
        '\\' -> 
            case peek (source lexer) of 
                Nothing -> Left ("unterminated escape sequence in character literal", lexer)
                Just _ ->
                    let (char', lexer') = advance lexer
                    in case char' of 
                        'n'     -> Right (char', lexer')
                        't'     -> Right (char', lexer')
                        'r'     -> Right (char', lexer')
                        '\\'    -> Right (char', lexer')
                        '\''    -> Right (char', lexer')
                        '"'     -> Right (char', lexer')
                        _       -> Left ("invalid escape sequence", lexer')
        c | not (isPrintable c) -> Left ("invalid character in literal: " ++ [c], lexer)
        _ -> Right (char, lexer)

skipUntilClosingQuote :: Lexer -> Char -> Lexer 
skipUntilClosingQuote lexer quote = 
    case peek (source lexer) of 
        Nothing -> lexer
        Just char | char == quote -> 
            bump lexer
        Just _ -> 
            skipUntilClosingQuote (bump lexer) quote 

closeChar :: Lexer -> Either (String, Lexer) Lexer 
closeChar lexer = 
    case peek (source lexer) of 
        Nothing -> Left ("unterminated character literal", lexer)
        Just '\'' -> Right (bump lexer)
        Just _ ->
            let lexer' = skipUntilClosingQuote lexer '\'' 
            in Left ("character literal must contain only one character", lexer')

readChar :: Lexer -> Either (String, Lexer) Lexer -- forgot about payload, will need to modify slightly (I THINK I ADDED IT?)
readChar lexer = 
    case peek (source lexer) of 
        Nothing     -> Left ("unterminated character literal", lexer)
        Just '\''   -> Left ("empty character literal", bump lexer)
        Just _      -> do
            let (char, lexer') = advance lexer
            (char', lexer'') <- resolveChar char lexer'
            lexer''' <- closeChar lexer'' -- exit early if closeChar returns Left
            return (addCharToken char' lexer''')

readString :: String -> Lexer -> Either (String, Lexer) Lexer -- forgot about payload, will need to modify slightly
readString acc lexer =
    case peek (source lexer) of 
        Nothing -> Left ("unterminated string literal", lexer)
        Just '"' -> Right (addStringToken (reverse acc) (bump lexer))
        Just _ -> 
            let (c, lexer') = advance lexer -- safe to advance, we KNOW there's at least one token (I THINK I ADDED IT?)
            in if c == '\\' then
                case peek (source lexer') of 
                    Nothing     -> Left ("unterminated string literal", lexer')
                    Just 'n'    -> readString ('n' : acc) (bump lexer')
                    Just 't'    -> readString ('t' : acc) (bump lexer')
                    Just 'r'    -> readString ('r' : acc) (bump lexer')
                    Just '/'    -> readString ('/' : acc) (bump lexer')
                    Just '\''   -> readString ('\'' : acc) (bump lexer')
                    Just '"'    -> readString ('"' : acc) (bump lexer')
                    Just _      -> Left ("invalid escape sequence", skipUntilClosingQuote lexer' '"')
            else 
                readString (c : acc) lexer'

readRadixNumberHelper :: String -> (Char -> Bool) -> String -> Lexer -> Either (String, Lexer) (String, Lexer) 
readRadixNumberHelper acc cond name lexer =
    case peek (source lexer) of 
        Just '.' -> Left (name ++ " numbers cannot have decimal points", lexer)
        Just c | cond c -> 
            readRadixNumberHelper (c : acc) cond name (bump lexer) 
        _ -> Right (reverse acc, lexer)

readRadixNumber :: (Char -> Bool) -> Char -> String -> Lexer -> Either (String, Lexer) Lexer 
readRadixNumber cond notation name lexer =
    let lexer' = bump lexer 
    in case peek (source lexer') of 
        Nothing -> Left (name ++ " number must have at least one digit after 0" ++ [notation], lexer')
        Just c | not (cond c) ->
            Left (name ++ " number must have at least one digit after 0" ++ [notation], lexer')
        Just _ -> do 
            (lexeme, lexer'') <- readRadixNumberHelper "" cond name lexer'
            return (addIntToken lexeme lexer'')

readDecimalNumberHelper :: String -> Bool -> Bool -> Lexer -> Either (String, Lexer) Lexer 
readDecimalNumberHelper acc isFloat seenDot lexer =
    case peek (source lexer) of 
        -- Reached end of the source file => still a valid integer / float
        Nothing -> 
            if isFloat then 
                Right (addFloatToken acc lexer)
            else
                Right (addIntToken acc lexer)
        -- Integer
        Just c | isDigit c -> 
            readDecimalNumberHelper (c : acc) isFloat seenDot (bump lexer)
        -- Invalid floating point
        Just '.' | seenDot -> 
            Left ("malformed float literal", (bump lexer))
        -- Floating point
        Just '.' | not seenDot ->
            let (c', lexer') = advance lexer 
            in readDecimalNumberHelper (c' : acc) True True lexer' -- isFloat = True, seenDot = True
        -- Scientific notation
        Just c | c == 'e' || c == 'E' ->
            let (c', lexer') = advance lexer 
            in let acc' = c' : acc 
            in case peek (source lexer') of 
                Nothing -> Left ("malformed scientific notation", lexer')
                Just c'' ->
                    let (acc'', lexer'') = if c'' == '+' ||  c'' == '-' then (c'' : acc' ,bump lexer') else (acc', lexer')
                    -- 3e+ 
                    -- 3e0
                    -- 3e+1
                    in case peek (source lexer'') of 
                        Nothing -> Left ("malformed scientific notation", lexer'')
                        Just c''' | isDigit c''' -> readDecimalNumberHelper (c''' : acc'') isFloat seenDot (bump lexer'')
                        Just _ -> Left ("malformed scientific notation", lexer'')
        -- Next character is not a digit => valid integer / float
        Just _ -> 
            if isFloat then 
                Right (addFloatToken acc lexer)
            else
                Right (addIntToken acc lexer)
            -- need to check if it is a float here
        
readDecimalNumber :: Lexer -> Either (String, Lexer) Lexer 
readDecimalNumber lexer =
    readDecimalNumberHelper "" False False lexer

readNumber :: Char -> Lexer -> Either (String, Lexer) Lexer 
readNumber char lexer =
    if char == '0' then 
        case peek (source lexer) of 
            Nothing -> readDecimalNumber lexer
            Just char | char == 'x' || char == 'X' -> readRadixNumber isHexDigit 'x' "hexadecimal" lexer
            Just char | char == 'b' || char == 'B' -> readRadixNumber isBinaryDigit 'b' "binary" lexer
            Just char | char == 'o' || char == '0' -> readRadixNumber isOctalDigit 'o' "octal" lexer
            Just char -> readDecimalNumberHelper (show char) False False lexer
    else 
        readDecimalNumber lexer
          
buildIdentifier :: String -> Lexer -> (String, Lexer) -- need to actually build the identifier, so return a (String, Lexer)
buildIdentifier lexeme lexer =
    case peek (source lexer) of 
        Just char | isIdentiferChar char -> 
            let (_, lexer') = advance lexer
            in buildIdentifier (char : lexeme) lexer'
        _ -> (reverse lexeme, lexer) -- we've built the identifier or keyword (DON'T FORGET TO REVERSE)

readIdentifier :: Lexer -> Lexer 
readIdentifier lexer =
    let (lexeme, lexer') = buildIdentifier "" lexer
    in case lexeme of 
        -- Literals
        "true"      -> addToken lexeme TrueLiteral lexer'
        "false"     -> addToken lexeme FalseLiteral lexer'
        "and"       -> addToken lexeme And lexer'
        "or"        -> addToken lexeme Or lexer'
        "not"       -> addToken lexeme Not lexer'
        -- Keywords
        "fun"       -> addToken lexeme Fun lexer'
        "do"        -> addToken lexeme Do lexer'
        "end"       -> addToken lexeme End lexer'
        "var"       -> addToken lexeme Var lexer'
        "if"        -> addToken lexeme If lexer'
        "then"      -> addToken lexeme Then lexer'
        "else"      -> addToken lexeme Else lexer'
        "while"     -> addToken lexeme While lexer'
        "return"    -> addToken lexeme Return lexer'
        -- Identifier
        _           -> addIdentifierToken lexeme lexer'
   
readToken :: Lexer -> Lexer 
readToken lexer = 
    let (char, lexer') = advance lexer in 
        case char of 
            -- Punctuation
            '(' -> addToken [char] LeftParen lexer'
            ')' -> addToken [char] RightParen lexer'
            ',' -> addToken [char] Comma lexer' 
            -- Skip these characters
            ' ' -> lexer'
            '\r' -> lexer'
            '\t' -> lexer'
            '\n' -> lexer'
            -- Line Comment 
            '#' -> readLineComment lexer 
            -- Operators
            '=' -> case peek (source lexer) of 
                        Just '=' -> addToken "==" EqualEqual (bump lexer)
                        _ -> addToken "=" Equal lexer
            '!' -> case peek (source lexer) of 
                        Just '=' -> addToken "!=" BangEqual (bump lexer)
                        _ -> addToken "!" Illegal lexer -- '!' is not a valid token
            '<' -> case peek (source lexer) of 
                        Just '=' -> addToken "<=" LessEqual (bump lexer)
                        Just '<' -> addToken "<<" LessLess (bump lexer)
                        _ -> addToken "<" Less lexer
            '>' -> case peek (source lexer) of 
                        Just '=' -> addToken ">=" GreaterEqual (bump lexer)
                        Just '>' -> addToken ">>" GreaterGreater (bump lexer)
                        _ -> addToken ">" Greater lexer
            '+' -> addToken "+" Plus lexer 
            '-' -> addToken "-" Minus lexer 
            '*' -> addToken "*" Star lexer        
            '/' -> addToken "/" Slash lexer 
            '%' -> addToken "%" Percent lexer 
            '&' -> addToken "&" Amp lexer 
            '|' -> addToken "|" Pipe lexer 
            '^' -> addToken "^" Caret lexer 
            '~' -> addToken "~" Tilde lexer 
            -- Literals
            -- Indentifier
            char' | isIdentiferStart char' -> readIdentifier lexer
            -- Char Literal
            '\'' -> case readChar lexer' of 
                    Left (msg, lexer'') ->
                    Right (lexer'') lexer''
                    
            -- String Literal
            -- '"' -> readString "" lexer' => returns a Maybe
            -- Int / Float Literal
            -- char' | isDigit char' -> readNumber char lexer'

           
            -- Character not supported
            _ -> reportError [char] ("unexpected character " ++ [char]) lexer

            

readTokens :: Lexer -> Lexer 
readTokens lexer = 
    case peek (source lexer) of 
        Nothing -> 
            lexer {
                tokens = reverse (tokens (addEofToken lexer))
            }
        Just _ ->
            let lexer = lexer -- need to figure this part out
                    { start = curr lexer
                    , startPos = (lexPos lexer)
                    }
            in readTokens (readToken lexer)
        
