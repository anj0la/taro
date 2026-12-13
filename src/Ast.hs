module Ast where 

import Token (Token(..), TokenKind(..))

-- IDENTIFIER TYPE

type Ident = String 

-- BINARY OPERATIONS

data binaryOp 
    = Add -- arithmetic
    | Sub 
    | Mul 
    | Div
    | Mod
    | Eq -- comparision
    | Neq 
    | Lt 
    | Lte 
    | Gt 
    | Gte 
    | And -- logical
    | Or 
    | BAnd -- bitwise
    | BOr 
    | BXor 
    | Shl
    | Shr
    deriving (Show, Eq)

data unaryOp 
    = Not -- logical
    | Neg -- arithmetic (e.g., -x)
    deriving (Show, Eq)

-- LITERALS

data Literal 
    = LiteralInt Int 
    | LiteralFloat Double 
    | LiteralChar Char 
    | LiteralString String 
    | LiteralBool Bool 
    deriving (Show, Eq)

-- PROGRAM

newtype Program = Program [Stmt] deriving (Show, Eq)

-- DECLARATIONS

data Decl 
    = FunDecl (Maybe Ident) [Ident] BlockStmt 
    | VarDecl Ident Expr 

-- STATEMENTS

data Stmt 
    = DeclStmt Decl 
    | ExprStmt Expr 
    | ReturnStmt (Maybe Expr)
    | IfStmt Expr BlockStmt (Maybe BlockStmt)
    | WhileStmt Expr BlockStmt 
    | BlockStmt [Stmt] -- not sure if this is correct?

-- EXPRESSIONS

data Expr 
    = LitInt Int 
    | LitFloat Double 
    | LitChar Char 
    | LitString String 
    | LitBool Bool 
    | Var Ident 
    | Binary BinaryOp Expr Expr -- includes assignment expression (language is mutable)
    | Unary UnaryOp Expr 
    | Group Expr 
    | Call Expr [Expr]


