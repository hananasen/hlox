{- 
Module      :  Interpreter
Description :  Implementation of an interpreter for the Lox language.

Author  :  c19hln
Version : 1.0 
Since   : 2023-03-05
-}

module Interpreter where 
import System.IO
import Data.List
import Text.Read
import Tokens
import Scanner 
import Parser 
import Data.Either
import Control.Exception
import Data.Maybe
import Data.Fixed
import Data.Char

-- this is only for unit testing. Difficult to test IO-monads..             
test :: [Char] -> String
test contents =
    do 
        interpret $ parse $ scanTokens contents

test2 :: [Char] -> IO ()
test2 filename =
    do 
        file <- openFile filename ReadMode 
        contents <- hGetContents file 
        print $ interpret $ parse $ scanTokens contents

interpret :: Program -> [Char]
interpret p = 
    case executeStatements (getStmts p) [] [] of 
        Right (env, out) -> out
        Left err -> err

getStmts :: Program -> [Stmt]
getStmts (Program stmts) = stmts

executeStatements :: [Stmt] -> Env -> [Char] -> Either loxError (Env, [Char])
executeStatements stmts env output
    | null stmts = Right (env, output)
    | otherwise = 
        case evalStmt (head stmts) env  of 
            Right (env2, []) -> executeStatements (tail stmts) env2 output
            Right (env2, out) -> executeStatements (tail stmts) env2 (output++out)
            Left err -> Left err
        
-- ----------------------------- Evaluate Statements
evalStmt :: Stmt -> Env -> Either loxError (Env, [Char])
evalStmt (PrintStmt value) env = 
    evalPrint value env >>= \(v, e) -> Right (e, show v)
evalStmt (VarDecl (Variable name) maybeValue) env = 
    evalVarDecl (getLexeme name) maybeValue env >>= \(v, e) -> Right (e, []) 
evalStmt (ExprStmt expr) env = 
    evalExpr expr env >>= \(v, e) -> Right (e, [])
evalStmt (Block statements) env =
    executeStatements statements ([]:env) [] >>=  \(e,out) -> Right (popEnv e,out)

evalStmt (WhileStmt expr body) env = 
    evalWhileStmt (WhileStmt expr body) env [] >>= \(e,out) -> Right (e,out)

evalStmt (IfStmt condition thenBranch maybeElse) env = 
    evalExpr condition env >>= \(v, e) -> 
        if isTruthy v then 
            evalStmt thenBranch e >>= \(e, out) -> Right (e, out)
        else 
            case maybeElse of 
                Nothing -> Right (e,[])
                Just elseBranch -> 
                    evalStmt elseBranch e >>= \(e, out) -> Right (e, out)

    

evalWhileStmt :: Stmt -> Env -> [Char] -> Either loxError (Env, [Char])
evalWhileStmt (WhileStmt expr body) env str =
    -- first evaluate the expression (ex a==b)
    evalExpr expr env >>= \(v, e) -> 
        if isTruthy v 
            then 
                -- run the whole list of statements, produce string output.
                evalStmt body e >>= \(e2, out) ->
                    -- recursively evaluate the while statement
                    evalWhileStmt (WhileStmt expr body) e2 str >>= \(newEnv, out2) ->
                        -- concatenate result
                        Right (newEnv, str++out++out2)
            else Right (e, str)
        
evalPrint :: Expr -> Env ->  Either loxError (Value, Env)
evalPrint expr env = evalExpr expr env
        
evalVarDecl :: String -> Maybe Expr -> Env -> Either loxError (Value, Env)
evalVarDecl name maybeInitializer env = 
    case maybeInitializer of 
        Just initializer -> initializer' name initializer env
        Nothing -> Right (VNull , addBinding name VNull env) 

-- Function initializer' 
-- Given that the var declaration has an initializer, this 
-- function will add the initializer to the environment.
-- takes the variable name, a value in the form of an expression as well as the environment
-- returns - either the value and new environment or error
initializer' :: String -> Expr -> Env -> Either loxError (Value, Env)    
initializer' name expr env = 
    case evalExpr expr env of 
        Right (value, env2) -> Right (value, addBinding name value env2)
        Left err -> err

-- ----------------------------- Evaluate Expressions
evalExpr :: Expr -> Env -> Either loxError (Value, Env) 
-- Literals
evalExpr (Literal (NUM a)) env = Right (VFloat a, env)
evalExpr (Literal TRUE_LIT) env = Right (VBool True,env)
evalExpr (Literal FALSE_LIT) env = Right (VBool False, env)
evalExpr (Literal NIL_LIT) env = Right (VNull , env) 
evalExpr (Literal NONE) env = Right (VNull , env) 
evalExpr (Literal (STR a)) env = Right (VStr a , env)
 
-- Variable declarations
evalExpr (Variable name) env = 
    let nameStr = getLexeme name 
    in 
        case lookupVariable nameStr env of 
            Nothing -> Left $ loxError (" Variable "++nameStr++" not found") name
            Just value -> Right (value, env)

-- Grouping 
evalExpr (Grouping expr) env = evalExpr expr env

-- Assignment
evalExpr (Assignment var value) env = 
    evalExpr value env >>= \(val, newEnv) -> 
        let token = getToken var
        in
        case updateBinding newEnv (getLexeme token) val  of 
            Just environment -> Right (val, environment)
            Nothing -> Left $ loxError (" Variable "++getLexeme token++" not in scope") token

-- Unary
evalExpr (Unary (UnaryOp op) right) env =
    evalExpr right env >>= \(r, e) -> 
        case getTokenType op of 
                MINUS -> checkNumberOperand op r env >>= (\(v, e) -> Right (negate' v, e))
                BANG -> Right (VBool $ not $ isTruthy r, e)
-- Binary 
evalExpr (Binary left (BinaryOp op) right) env 
    | type' == AND = evalAnd left right env
    | type' == OR = evalOr left right env
    | otherwise = 
        evalExpr left env >>= 
            \(l, e1) -> evalExpr right e1 >>= 
                \(r, e2) -> evalBinary l r op e2
    where type' = getTokenType op


-- Logical statements
evalAnd :: Expr -> Expr -> Env -> Either loxError (Value, Env)
evalAnd left right env = 
    evalExpr left env >>= \(l, e1) -> 
        if not $ isTruthy l then Right (l, e1)
        else evalExpr right e1
    

evalOr :: Expr -> Expr -> Env -> Either loxError (Value, Env)
evalOr left right env = 
    evalExpr left env >>= \(l, e1) -> 
            if isTruthy l then Right (l, e1)
            else  evalExpr right e1 


-- Binary
evalBinary :: Value -> Value -> Token -> Env -> Either loxError (Value, Env)
evalBinary val1 val2 token env 
    | op == BANG_EQUAL = Right (VBool $ not $ isEqual val1 val2, env)
    | op == EQUAL_EQUAL = Right (VBool $ isEqual val1 val2, env)
    | op == LESS = checkNumberOperands token val1 val2 >>= \() -> Right (less' val1 val2, env)
    | op == GREATER = checkNumberOperands token val1 val2 >>= \() -> Right (greater' val1 val2, env)
    | op == LESS_EQUAL = checkNumberOperands token val1 val2 >>= \() -> Right (lessEqual' val1 val2, env)
    | op == GREATER_EQUAL = checkNumberOperands token val1 val2 >>= \() -> Right (greaterEqual' val1 val2, env)
    | op == STAR = checkNumberOperands token val1 val2 >>= \() -> Right (multiply' val1 val2, env)
    | op == SLASH = checkNumberOperands token val1 val2 >>= \() -> Right (divide' val1 val2, env)
    | op == MINUS = checkNumberOperands token val1 val2 >>= \() -> Right (subtract' val1 val2, env)
    | op == PLUS = fmap (\res -> (res, env)) (add' val1 val2 token) --(, env) <$> add' val1 val2
    where 
        op = getTokenType token
        less' (VFloat x) (VFloat y) = VBool $ x < y
        greater' (VFloat x) (VFloat y) = VBool $ x > y
        lessEqual' (VFloat x) (VFloat y) =  VBool $ x <= y
        greaterEqual' (VFloat x) (VFloat y) = VBool $ x >= y
        multiply' (VFloat x) (VFloat y) = VFloat $ x * y
        divide' (VFloat x) (VFloat y) = VFloat $ x / y
        subtract' (VFloat x) (VFloat y) = VFloat $ x - y

add' :: Value -> Value -> Token -> Either loxError Value
add' (VStr x) (VStr y) _ = Right $ VStr $ x++y  
add' (VFloat x) (VFloat y) _ = Right $ VFloat $ x+y
add' _ _ token = Left $ loxError " Expected either two string literals or two numbers" token


-- ---------------------------- HELPERS
getToken :: Expr -> Token 
getToken (Variable token) = token 
getToken _ = error "expect variable expression"

isEqual :: Value -> Value -> Bool 
isEqual VNull VNull = True 
isEqual VNull val = False 
isEqual val VNull = False 
isEqual val1 val2 = val1 == val2

checkNumberOperands :: Token -> Value -> Value -> Either loxError ()
checkNumberOperands token (VFloat x) (VFloat y) = Right () 
checkNumberOperands token _ _ = Left $ loxError " Operands must be numbers." token

checkNumberOperand :: Token -> Value  -> Env ->  Either loxError (Value, Env) 
checkNumberOperand token (VFloat a) env = Right (VFloat a, env)
checkNumberOperand token _  _ = Left $ loxError " Operand must be a number." token

negate' :: Value -> Value 
negate' (VFloat a) = VFloat (-a)

isTruthy :: Value -> Bool 
isTruthy VNull = False 
isTruthy (VBool False) = False
isTruthy _ = True

loxError :: String -> Token -> a 
loxError message token = 
    error ("Error: [line: "++show (getLine' token)++"] "++message)


-------------------------------------------------- Environment, to be in a separate file.
-- Value might need something for a function, if we need functions :)
data Value = VFloat Float | VStr String | VBool Bool | VNull deriving(Eq)

instance Show Value where 
    show (VFloat a) = 
        if mod' a 1.0 == 0.0 
            then show (round a :: Int)++"\n"
        else show a++"\n" 
    show (VStr a) = a++"\n" 
    show (VBool a) = map toLower (show a++"\n") 
    show VNull = "nil"++"\n"
    
type Env = [Bindings] 
    
type Bindings = [(String, Value)] 

-- Function addEnv
-- adds a new scope to the environment
addEnv :: String -> Value -> Env -> Env
addEnv var val env = [(var, val)] : env

-- popEnv - removes first scope in the environment
popEnv :: Env -> Env 
popEnv [] = []
popEnv [first] = []
popEnv (first:rest) = rest

-- Function addBinding
-- adds a binding aka tuple of (String, Value) to the current scope in the environment.
addBinding :: String -> Value -> Env -> Env 
addBinding var val ((bindings : rest) : env) =
    (newBinding:bindings:rest):env
    where newBinding = (var, val)
addBinding var val env = addEnv var val env


lookupVariable :: String -> Env -> Maybe Value 
lookupVariable _ [] = Nothing 
lookupVariable name (first:rest) =
    case lookup name first of 
        Just value -> Just value 
        Nothing -> lookupVariable name rest


updateBinding :: Env -> String -> Value -> Maybe Env
updateBinding env key newVal =
  case getBindingIndex env key of
    Just idx ->
      let bindings = env !! idx 
          newBindings = replaceValue key newVal bindings
      in Just (replaceBindings env newBindings idx)
    Nothing -> Nothing

getBindingIndex :: Env -> String -> Maybe Int 
getBindingIndex env key =
    case findIndex (isJust . lookup key) env of 
        Just idx -> Just idx 
        Nothing -> Nothing

replaceBindings :: Env -> Bindings -> Int -> Env 
replaceBindings env newBindings idx =
    take idx env ++ [newBindings] ++ drop (idx + 1) env

replaceValue :: String -> Value -> Bindings -> Bindings 
replaceValue key newVal currentBindings = 
    map (\(k, v) -> if k == key then (k, newVal) else (k, v)) currentBindings
          
