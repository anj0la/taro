module Value(Value(..)) where 

data Value 
    = VInt Int 
    | VFloat Double
    | VChar Char 
    | VString String
    | VBool Bool 
    | VFunction -- TODO: fill in later    