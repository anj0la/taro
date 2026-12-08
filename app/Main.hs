module Main (main) where

import Position ( Position(..) ) -- importing just Position (Haskell infers the fields)
import Token(Token(..))
import Lexer

printTokens :: [Token] -> IO ()
printTokens tokens = do
    mapM_ (\x -> do 
        putStrLn (concat ["lexeme: ", lexeme x, " line: ", show (line (pos x)), " col: ", show (col (pos x))])
        ) tokens


main :: IO ()
main = do
    let source_text = "var x = 3e-10" 
    let lexer = readTokens (Lexer.init source_text)
    print source_text
    printTokens (tokens lexer)

    --let pos = Position 1 1
    --print pos 
    -- print "Hello Haskell!"