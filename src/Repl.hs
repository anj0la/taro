module Repl where 

import Ast (Decl, Stmt, Expr)

data Repl -- for the REPL only, separate from the AST
    = ReplDecl Decl 
    | ReplStmt Stmt 
    | ReplExpr Expr 
