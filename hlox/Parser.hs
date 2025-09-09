{- 
Module      :  Parser
Description :  Implementation of a parser for the Lox language.

Author  :  c19hln
Version : 1.0 
Since   : 2023-02-01
-}

module Parser (parse, parseLox, getStatements, declaration) where
import System.Exit
import Data.Either
import Tokens
import Scanner 
import Data.Maybe
import Data.List

-- Function to be able to start testing. 
-- Uses scanTokens to produce a list of tokens
parseLox :: [Char] -> Program
parseLox str = parse $ scanTokens str   


parse :: [Token] -> Program
parse tokens = 
    Program $ getStatements tokens

-- Function getStatements: 
-- Given a list of Tokens, produces a corresponding list of statements to a Program datatype.
-- Input: List of Tokens
-- Returns: List of Stmts
getStatements :: [Token] -> [Stmt]
getStatements [] = []
getStatements (token:tokens)
    | first == EOF = []
    | otherwise = stmt:getStatements remain
    where first = getTokenType token
          (stmt,remain) = declaration (token:tokens)


-- --------------------- DECLARATION PRODUCTIONS

declaration :: [Token] -> (Stmt, [Token])
declaration (token:tokens) 
    | firstType == VAR = varDeclaration tokens 
    | firstType == FUN = funDeclaration "function" tokens
    | otherwise = statement (token:tokens)
    where firstType = getTokenType token

funDeclaration :: [Char] -> [Token] -> (Stmt, [Token])
funDeclaration kind (token:tokens) =
    let remain1 = consume IDENTIFIER (token:tokens) (" Expect " ++ kind ++ " name.") 
        remain2 = consume LEFT_PAREN remain1  (" Expect '(' after " ++ kind ++ " name." )
        (params, remain3) = getParams [] remain2
        remain4 = consume RIGHT_PAREN remain3 " Expect ')' after parameters." 
        remain5 = consume LEFT_BRACE remain4 (" Expect '{' before " ++ kind ++ " body." )
        (body, finalRemain) = blockStatement remain5 
    in 
        (FuncDecl token params body, finalRemain)

-- Function getParams:
-- Recursively fetches the parameters until the final ')', does not 
-- consume the right paren.
-- Input: list of params to fill and corresponding tokens.
-- Returns: Compiled list of parameters and remaining tokens.
getParams :: [Token] -> [Token] -> ([Token], [Token])
getParams params (token:tokens) =
    do 
        if check' RIGHT_PAREN token 
            then (params, token:tokens)
        else 
            if length params >= 255
                then loxError token " Can't have more than 255 parameters."
            else 
                let remain = consume IDENTIFIER (token:tokens) " Expect parameter name."
                    maybeRemain2 = match [COMMA] remain
                in 
                    case maybeRemain2 of 
                        Just remain2 -> getParams (params++[token]) remain2
                        Nothing -> (params++[token], remain)
                


varDeclaration :: [Token] -> (Stmt, [Token])
varDeclaration (token:tokens) =
    let remain = consume IDENTIFIER (token:tokens) " Expect variable name."
        maybeRemain = match [EQUAL] remain 
    in 
        case maybeRemain of 
            Just maybeRemain -> varDeclInitializer token maybeRemain
            Nothing -> (VarDecl (Variable token) Nothing, 
                        consume SEMICOLON remain " Expect ';' after variable declaration.")
                

varDeclInitializer :: Token -> [Token] -> (Stmt, [Token])
varDeclInitializer op tokens =
    let (init, remain) = expression tokens
    in  
        (VarDecl (Variable op) (Just init), consume SEMICOLON remain " Expect ';' after variable declaration.")

-- --------------------- STATEMENT PRODUCTIONS

statement :: [Token] -> (Stmt, [Token])
statement (token:tokens)
    | firstType == IF = ifStatement tokens
    | firstType == PRINT = printStatement tokens
    | firstType == RETURN = returnStatement token tokens 
    | firstType == WHILE = whileStatement tokens
    | firstType == LEFT_BRACE = blockStatement tokens
    | firstType == FOR = forStatement tokens
    | otherwise =  expressionStatement (token:tokens)
    where firstType = getTokenType token
    

ifStatement :: [Token] -> (Stmt, [Token])
ifStatement tokens =
    let remain = consume LEFT_PAREN tokens " Expect '(' after 'if'."
        (condition, remain2) = expression remain 
        remain3 = consume RIGHT_PAREN remain2 " Expect ')' after 'if condition'."
        (thenBranch, remain4) = statement remain3 
    in        
        case match [ELSE] remain4 of 
            Just remainingAlmostFinal -> 
                let (elseBranch, remainingFinal) = statement remainingAlmostFinal
                in
                    (IfStmt condition thenBranch (Just elseBranch), remainingFinal)
            Nothing -> (IfStmt condition thenBranch Nothing, remain4) 


printStatement :: [Token] -> (Stmt, [Token])
printStatement tokens = 
    let (value, remain1) = expression tokens
        remain2 = consume SEMICOLON remain1 "Expect ';' after value."
    in 
        (PrintStmt value, remain2)


returnStatement :: Token -> [Token] -> (Stmt, [Token])
returnStatement keyword (token:tokens)  
    | not isSemicolon = 
            (ReturnStmt keyword (Just value) , remainNotSemicolon)
    | isSemicolon = (ReturnStmt keyword Nothing, remainSemicolon)
    where isSemicolon = check' SEMICOLON token 
          remainSemicolon = consume SEMICOLON (token:tokens) " Expect ';' after return value."
          (value, remainAfterValue) = expression (token:tokens)
          remainNotSemicolon = consume SEMICOLON remainAfterValue " Expect ';' after return value."


forStatement :: [Token] -> (Stmt, [Token])
forStatement tokens =
    let remain = consume LEFT_PAREN tokens "Expect '(' after 'for'."
        (initializer, remain2) = getInitializer remain 
        (condition, remain3) = getCondition remain2 
        remain4 = consume SEMICOLON remain3 " Expect ';' after loop condition."
        (increment, remainAfterIncrement) = getIncrement remain4
        remainRightParen = consume RIGHT_PAREN remainAfterIncrement " Expect ')' after for clauses."
        (body, finalRemain) = statement remainRightParen 
    in 
        (ForStmt initializer condition increment body, finalRemain)

-- Function getInitializer:
-- Given a list of tokens, compile the initializer in the for statement.
-- Can either be just ';', assignment or a variable declaration.
-- Input: Tokens 
-- Returns: Either a statement or Nothing(if just ';'), the remaining token list. 
getInitializer :: [Token] -> (Maybe Stmt, [Token])
getInitializer (token:tokens)
    | first == VAR || first == IDENTIFIER = 
        let (stmt, remain) = declaration (token:tokens)
        in 
            (Just stmt, remain)
    | first == SEMICOLON = (Nothing, tokens)
    | otherwise =  loxError token " Expecting initializer, assignment or ;; in for statement" 
    where first = getTokenType token

-- Function getCondition:
-- Given a list of tokens, compile the condition in the for statement. 
-- Could be a semicolon or an expression.
-- Input: list of tokens.
-- Returns: An expression or nothing (if ';'), the remaining tokens. 
getCondition :: [Token] -> (Maybe Expr, [Token])
getCondition (token:tokens)
    | first == SEMICOLON = (Nothing, (token:tokens)) -- need to consume the ; after this function 
    | otherwise = 
        let (expr, remain) = expression (token:tokens)
        in 
            (Just expr, remain)
    where first = getTokenType token

-- Function getIncrement:
-- Given a list of tokens, compile the increment part of the for statement
-- Could be a semicolon or an expression.
-- Input: list of tokens.
-- Returns: An expression or nothing (if ';'), the remaining tokens. 
getIncrement :: [Token] -> (Maybe Expr, [Token])
getIncrement (token:tokens)
    | first == RIGHT_PAREN = (Nothing, (token:tokens))
    | otherwise =
        let (increment,remain) = expression (token:tokens)
        in 
            (Just increment, remain)
    where first = getTokenType token


whileStatement :: [Token] -> (Stmt, [Token])
whileStatement tokens =
   let remain1 = consume LEFT_PAREN tokens "Expect '(' after 'while'."
       (condition, remain2) = expression remain1 
       remain3 = consume RIGHT_PAREN remain2 "Expect ')' after condition."
       (body, remainFinal) = statement remain3
    in 
        (WhileStmt condition body, remainFinal) 


blockStatement :: [Token] -> (Stmt, [Token])
blockStatement (token:tokens) =
    let (blockStmt, remain1) = getBody [] (token:tokens)
        remain2 = consume RIGHT_BRACE remain1 " Expect '}' after block." 
    in 
        (blockStmt, remain2)

-- Function getBody:
-- Compile the body of a block statement.
-- Input: List of statements to fill, list of tokens.
-- Returns: statement (body) and remaining list of tokens
getBody ::  [Stmt] -> [Token] -> (Stmt, [Token])
getBody stmts (token:tokens)
    | not isAtEnd' && not atRightBrace = getBody (stmts++[stmt]) remain
    | otherwise = (Block stmts, token:tokens)
    where 
        isAtEnd' = isAtEnd (token:tokens) 
        atRightBrace = check' RIGHT_BRACE token
        (stmt, remain) = declaration (token:tokens) 


expressionStatement :: [Token] -> (Stmt, [Token])
expressionStatement tokens =
    let (expr, remain1) = expression tokens
        remain2 = consume SEMICOLON remain1 " Expect ';' after expression."
    in 
        (ExprStmt expr, remain2)

-- --------------------- EXPRESSION PRODUCTIONS


expression :: [Token] -> (Expr, [Token])
expression = assignment


equality :: [Token] -> (Expr, [Token])
equality tokens =
        let (expr,remainingTokens) = comparison tokens 
        in 
            buildExpr [BANG_EQUAL, EQUAL_EQUAL] expr remainingTokens comparison


comparison :: [Token] -> (Expr, [Token])
comparison tokens = 
    let (expr,remainingTokens) = term tokens 
    in 
        buildExpr [GREATER, GREATER_EQUAL, LESS, LESS_EQUAL] expr remainingTokens term


term :: [Token] -> (Expr, [Token])
term tokens =
    let (expr,remainingTokens) = factor tokens 
    in 
        buildExpr [MINUS, PLUS] expr remainingTokens factor


factor :: [Token] -> (Expr, [Token])
factor tokens =
    let (expr,remainingTokens) = unary tokens 
    in 
        buildExpr [SLASH, STAR] expr remainingTokens unary


unary :: [Token] -> (Expr, [Token])
unary tokens =
    let maybeRemain = match [BANG, MINUS] tokens
    in
        case maybeRemain of 
            Just remain -> 
                let (operator:_) = tokens 
                    (right',remain2) = unary remain 
                in
                    (expressionUnary operator right',remain2)
            Nothing -> call tokens 

     
primary :: [Token] -> (Expr, [Token])
primary tokens = 
    let maybeRemain = match [NUMBER, STRING, NIL, FALSE, TRUE, LEFT_PAREN, IDENTIFIER] tokens 
    in 
        case maybeRemain of 
            Just remain -> primaryExpression tokens
            Nothing -> loxError (head tokens)  " expected expression" 


primaryExpression :: [Token] -> (Expr, [Token])
primaryExpression tokens
    | firstType == NUMBER = (expressionLiteral $ head tokens, tail tokens)
    | firstType == STRING = (expressionLiteral $ head tokens, tail tokens)
    | firstType == NIL = (Literal NIL_LIT, tail tokens)
    | firstType == FALSE = (Literal FALSE_LIT, tail tokens)
    | firstType == TRUE = (Literal TRUE_LIT, tail tokens)
    | firstType == IDENTIFIER = (Variable $ head tokens, tail tokens)
    | firstType == LEFT_PAREN = (Grouping expr, remainLeftParen)
    | otherwise = loxError (head tokens) " expected expression"
    where firstType = getTokenType $ head tokens
          (expr, remain2) = expression $ tail tokens 
          remainLeftParen = consume RIGHT_PAREN remain2 " expression should terminate with )" 


-- Function expressionUnary:
-- Create a unary expression.
-- Input: Operator (Token) and expression
-- Returns: A unary expression
expressionUnary :: Token -> Expr ->  Expr 
expressionUnary token expr =
    Unary (UnaryOp token) expr 
 
-- Function expressionBinay:
-- Create a BinaryExpression.
-- Input: Operator (Token) and expression
-- Returns: A binary expression
expressionBinary :: Expr -> BinaryOp -> Expr -> Expr 
expressionBinary = Binary  

-- Function expressionLiteral:
-- Create a Literal
-- Input: Token with either a STR, ID or NUM literal.
-- Returns: Literal
expressionLiteral :: Token -> Expr 
expressionLiteral token 
    | isNone = error "Expect literal"
    | otherwise = Literal l 
    where 
        l = getLiteral token
        isNone = l == NONE


or' :: [Token] -> (Expr, [Token])
or' tokens =
    let (expr, remain) = and' tokens 
    in 
        buildExpr [OR] expr remain and'


and' :: [Token] -> (Expr, [Token])
and' tokens =
    let (expr, remain) = equality tokens 
    in 
        buildExpr [AND] expr remain equality


assignment :: [Token] -> (Expr, [Token])
assignment tokens =
    let (expr, tokens2) = or' tokens
        maybeRemain = match [EQUAL] tokens2
    in 
        case maybeRemain of 
            Just remain -> assignmentExpression (head tokens2) expr remain
            Nothing -> (expr, tokens2)

-- Function assignmentDecl:
-- Given that the last token was of tokenType EQUAL, create an assignment expression
-- Input: Token of type EQUAL, expression before the equal token, and list of tokens.
-- Returns: AssignmentExpression and remaining list of tokens
assignmentExpression :: Token -> Expr -> [Token] -> (Expr, [Token])
assignmentExpression equals expr tokens = 
    let (value, remain) = assignment tokens 
    in 
        if isVariable expr 
            then 
                (Assignment expr value, remain) 
        else 
            loxError equals " Invalid assignment target."


isVariable :: Expr -> Bool 
isVariable (Variable (TOKEN IDENTIFIER lexeme literal row)) = True 
isVariable _ = False

-- Function getName:
-- get the name of assignment expression. Should be identifier. 
-- making sure it is an identifier token. 
-- Input: Operator (Token) and expression
-- Returns: Expr
getName :: Expr -> Token 
getName (Variable token) = 
    do 
        case getTokenType token of 
            IDENTIFIER -> token 
            _ -> error "Expect token in variable!!"



call :: [Token] -> (Expr, [Token])
call tokens =
    let (expr, remain) = primary tokens 
    in 
        expressionCall expr remain


expressionCall :: Expr -> [Token] -> (Expr, [Token])
expressionCall expr tokens  =
    let maybeRemain = match [LEFT_PAREN] tokens
    in 
        case maybeRemain of 
            Just remain -> 
                let (expr2, remain2) = finishCall expr [] remain 
                in 
                    expressionCall expr2 remain2 
            Nothing -> (expr,tokens)


finishCall :: Expr -> [Expr]-> [Token] -> (Expr, [Token])
finishCall func params (token:tokens) =
    do 
        if check' RIGHT_PAREN token
            then  (Call func token params, tokens)
        else 
            if length params >= 255 
                then loxError token " Can't have more than 255 arguments."
            else 
                let 
                    (expr, tokens2) = expression (token:tokens)
                    maybeRemain = match [COMMA] tokens2
                in 
                    case maybeRemain of 
                        Just remain -> finishCall func (params++[expr]) remain
                        _ -> 
                            let remain2 = consume RIGHT_PAREN tokens2 "Expect ')' after arguments."
                            in 
                                (Call func (head tokens2) (params++[expr]), remain2)
    
    
-- --------------------- HELPERS    

-- Function buildExpr:
-- Input: List of tokentypes to match, the last fetched expression,
-- List of tokens and function (for instance comparison, primary, unary etc..)
-- Returns: Final expression and remaining list of tokens.
buildExpr :: [TokenType] -> Expr -> [Token] -> ([Token] -> (Expr, [Token])) ->  (Expr, [Token])
buildExpr tokenTypes expressions [] func = (expressions, [])
buildExpr tokenTypes expressions tokens func =
    let maybeOp = match tokenTypes tokens
    in 
        case maybeOp of 
            Just remainingTokens -> 
                let (previous:_) = tokens 
                    (right',remainingTokens2) = func remainingTokens
                in
                    buildExpr tokenTypes (expressionBinary expressions (BinaryOp previous) right') remainingTokens2 func
            Nothing -> (expressions, tokens)


advance :: [Token] -> [Token]
advance [] = []
advance (token:tokens) = tokens



-- Function check'
-- check if token is of given tokentype
-- Input: A tokentype and token
-- Returns: True if is of given tokentype, false otherwise.
check' :: TokenType -> Token -> Bool 
check' tokenType token = getTokenType token == tokenType


isAtEnd :: [Token] -> Bool 
isAtEnd [] =  error "List of tokens must terminate with EOF token"
isAtEnd tokens = 
    let (first:rest) = tokens 
    in 
        getTokenType first == EOF


-- Function match
-- Matches the first token with the given list of tokentypes.
-- Input: List of tokentypes and a list of tokens 
-- Returns: The tail of the token list(if matched any tokentypes) or Nothing
match :: [TokenType] -> [Token] -> Maybe [Token]
match expected (token:tokens) = 
    let 
        (first:rest) = expected 
    in 
        if check' first token then Just tokens 
        else 
            case rest of 
                [] -> Nothing 
                _ -> match rest (token:tokens)


loxError :: Token -> [Char] -> a
loxError token errorMessage =
    let 
        line = getLine' token 
        tokenType = getTokenType token 
        lexeme = getLexeme token 
    in 
        case tokenType of 
            EOF -> error  ("Error: [line: "++show line++"] at end"++errorMessage)
            _ -> error  ("Error: [line: "++show line++"] at: '"++lexeme++"'"++errorMessage)
        
            

consume :: TokenType -> [Token] -> [Char] -> [Token]
consume expected tokens errorMessage =
    let maybeRemain = match [expected] tokens 
    in 
        case maybeRemain of 
            Just remain -> remain
            Nothing -> loxError (head tokens) errorMessage


-- ------------------------------------ PRINTING

showStmts :: [Stmt] -> [Char]
showStmts [] = ""
showStmts [p] = show p
showStmts (p:ps) = show p ++ showStmts ps


instance Show Program where
    show (Program decs) = show (length decs) ++ "\n" ++ unlines (map show decs)

instance Show Stmt where
    show (ExprStmt expr) = show expr++";"
    show (PrintStmt expr) = "print"++show expr++";"
    show (WhileStmt (Assignment name value) stmt) = "while("++show name++"="++show value++")"++show stmt
    show (WhileStmt expr stmt) = "while("++show expr++")"++show stmt
    show (ReturnStmt keyword (Just expr)) = getLexeme keyword ++" "++ show expr ++ ";"
    show (ReturnStmt keyword Nothing) = getLexeme keyword ++ ";"
    show (IfStmt condition thenBranch (Just elseBranch)) = "if("++show condition ++")"++ show thenBranch ++"else"++ show elseBranch-- condition, then stmt, maybe else.)
    show (IfStmt condition thenBranch Nothing) = "if("++show condition++")" ++ show thenBranch -- condition, then stmt, maybe else.)
    show (VarDecl name (Just value)) = "V DEC -> "++show name++"="++show value++";"
    show (VarDecl name Nothing) = "V DEC -> "  ++ show name ++ ";"
    show (Block stmts) =  "{" ++ showStmts stmts ++ "}" -- with braces.
    show (FuncDecl function params block) =   "F DEC -> "++getLexeme function++"(" ++ showParams params ++ ")"++show block -- with braces.
        where
            showParams [] = ""
            showParams [p] = getLexeme p
            showParams (p:ps) = getLexeme p ++ "," ++ showParams ps
    show (ForStmt initializer condition increment body) = "for("++showInit initializer++showCond condition++showIncr increment++")"++show body
        where 
            showInit Nothing = ";"
            showInit (Just init) = show init
            showCond Nothing = ";"
            showCond (Just cond) = show cond++";"
            showIncr Nothing = ""
            showIncr (Just incr) = show incr

instance Show Expr where
    show (Literal (STR a)) = a
    show (Literal (ID a)) = a
    show (Literal (NUM a)) = show a
    show (Literal l) = show l
    show (Unary op expr) = "("++show op++show expr++")"
    show (Binary left op right)= "("++show left++show op++show right++")"
    show (Grouping expr) = "("++show expr++")"
    show (Variable name) = getLexeme name
    show (Assignment name value) = show name++"="++show value
    show (Call func token params) = show func ++"(" ++ showParams params ++ getLexeme token
        where
        showParams [] = ""
        showParams [p] = show p
        showParams (p:ps) = show p ++ "," ++ showParams ps
        


instance Show BinaryOp where 
    show (BinaryOp (TOKEN AND lexeme literal row)) = "&&"
    show (BinaryOp (TOKEN OR lexeme literal row)) = "||"
    show (BinaryOp token) = getLexeme token
    

instance Show UnaryOp where 
    show (UnaryOp token) = getLexeme token



