module Parser where 

import Ast
import Lexer
import Position ( Position(..) ) -- importing just Position (Haskell infers the fields)
import Token(Token(..))

-- PARSER TYPE 

data Parser = Parser 
    { tokens :: [Token]
    , errors :: [Error]
    }

init :: [Token] -> Parser 
init tok = Parser { tokens = tok, errors = [] }

-- HELPER FUNCTIONS

peek :: [Token] -> Maybe Token 
peek [] = Nothing 
peek (x : _) = Just x

-- WHEN THE PARSER IS EMPTY, WE KNOW THAT WE'VE FINISHED PROCESSING ALL TOKENS

peekNext :: [Token] -> Maybe Token 
peekNext [] = Nothing 
peekNext [_] = Nothing 
peekNext (_ : x : _) = Just x 

advance :: Parser -> Parser 
advance parser = parser { tokens = drop 1 (tokens parser) } -- used drop 1 instead of tail (need to fix that in thte lexer)

check :: TokenKind -> Parser -> Bool -- returns false when the parser is empty OR or if it doesn't match the token kind parameter
check kind parser = 
    case peek (tokens parser) of 
        Nothing -> False 
        Just token -> (kind token) == kind 