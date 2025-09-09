module Tokens where

-- Datatype TokenType
-- Used for assigning types of tokens
data TokenType = LEFT_PAREN | RIGHT_PAREN | LEFT_BRACE | RIGHT_BRACE |COMMA | DOT | MINUS | PLUS | SEMICOLON | SLASH | STAR | BANG | BANG_EQUAL | EQUAL | EQUAL_EQUAL | GREATER | GREATER_EQUAL | LESS | LESS_EQUAL | IDENTIFIER | STRING | NUMBER | AND | CLASS | ELSE | FALSE | FUN | FOR | IF | NIL | OR | PRINT | RETURN | SUPER | THIS | TRUE | VAR | WHILE | EOF deriving (Show, Eq)


-- Datatype Literal
-- Used for storing the actual values of string literals, identifiers, and numbers
data Literal = NONE | STR String | ID String | NUM Float | FALSE_LIT | TRUE_LIT | NIL_LIT deriving (Show, Eq)


-- Datatype Token
-- Represents the tokens the scanner produces and which are used as input for the parser
data Token = TOKEN TokenType String Literal Int deriving (Show, Eq)


-- Methods for accessing parts of the token datatype

-- Function headSafe:
-- Input: Token
-- Returns: first token in token list or Nothing if list is empty.
headSafe :: [Token] -> Maybe Token
headSafe [] = Nothing
headSafe tokens = Just $ head tokens 

-- Function getLexeme
-- Input: A token 
-- Returns: Corresponding token lexeme 
getLexeme :: Token -> String 
getLexeme (TOKEN type' lexeme literal _) 
    | type' == LEFT_BRACE = "{"
    | type' == RIGHT_BRACE = "}"
    | type' == LEFT_PAREN = "("
    | type' == RIGHT_PAREN = ")"
    | type' == COMMA = ","
    | type' == DOT = "."
    | type' == MINUS = "-"
    | type' == PLUS = "+"
    | type' == SEMICOLON = ";"
    | type' == SLASH = "/"
    | type' == STAR = "*"
    | type' == BANG = "!"
    | type' == BANG_EQUAL = "!="
    | type' == EQUAL = "="
    | type' == EQUAL_EQUAL = "=="
    | type' == GREATER = ">"
    | type' == GREATER_EQUAL = ">="
    | type' == LESS = "<"
    | type' == LESS_EQUAL = "<="
    | type' == IDENTIFIER = getLiteralStr literal
    | type' == STRING = getLiteralStr literal 
    | type' == NUMBER = getLiteralStr literal 
    | type' == AND = "&&"
    | type' == CLASS = "CLASS"
    | type' == ELSE = "ELSE"
    | type' == FALSE = "FALSE_LIT"
    | type' == FUN = "fun"
    | type' == FOR = "for"
    | type' == IF = "if"
    | type' == NIL = "NIL_LIT"
    | type' == OR = "||"
    | type' == PRINT = "print"
    | type' == RETURN = "return"
    | type' == SUPER = "super"
    | type' == THIS = "this"
    | type' == VAR = "var"
    | type' == WHILE = "while"
    | type' == EOF = "eof"
    | otherwise = error "no tokentype found"


-- Function getTokenType
-- Input: A token 
-- Returns: Corresponding token type 
getTokenType :: Token -> TokenType 
getTokenType (TOKEN tokentype _ _ _) = tokentype


getLiteralStr :: Literal -> String 
getLiteralStr (ID str) = str
getLiteralStr (STR str) = str
getLiteralStr (NUM a) = show a 
getLiteralStr _ = error "expecting ID, STR or NUM"


-- Function getLiteral
-- Input: A token 
-- Returns: Corresponding token literal 
getLiteral :: Token -> Literal 
getLiteral (TOKEN _ _ literal _) = literal 


-- Function getLine'
-- Input: A token 
-- Returns: Corresponding token line 
getLine' :: Token -> Int 
getLine' (TOKEN _ _ _ line) = line


-- These should be in separate file but for now in Tokens.
newtype Program = Program [Stmt] 

data Stmt = ExprStmt Expr
            | PrintStmt Expr
            | WhileStmt Expr Stmt -- condition body
            | ReturnStmt Token (Maybe Expr) -- either return; or return value;
            | IfStmt Expr Stmt (Maybe Stmt) -- condition, then stmt, maybe else..
            | Block [Stmt] 
            | VarDecl Expr (Maybe Expr) 
            | ForStmt (Maybe Stmt) (Maybe Expr) (Maybe Expr) Stmt-- might be an initializer or ;, might be condition or ; 
                                                                 --   might be an increment expression, and then block
            | FuncDecl Token [Token] Stmt -- Token function name, list of params, block

            
newtype BinaryOp = BinaryOp Token
newtype UnaryOp = UnaryOp Token

data Expr =  Literal Literal
           | Unary UnaryOp Expr 
           | Binary Expr BinaryOp Expr
           | Assignment Expr Expr -- name, value
           | Call Expr Token [Expr] -- callee, right parenthesis, list of arguments
           | Grouping Expr
           | Variable Token



  