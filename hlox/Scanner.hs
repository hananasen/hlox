{- |
Module      :  Scanner
Description :  Implementation of a scanner for the Lox language.

Author  :  c19hln
Version : 1.0 
Since   : 2023-02-01
-}

module Scanner (scanTokens) where
import Data.Char
import Data.List
import Tokens
import System.IO
import Data.Foldable
import Data.Maybe
import Text.Regex.Posix


scanTokens :: [Char] -> [Token]
scanTokens str = 
  let tokens = buildTokens str 1
  in 
    case tokens of 
      [] -> error "Impossible"
      _ -> tokens

-- Function buildTokens:
-- Input:
-- Returns: 
buildTokens :: [Char] -> Int -> [Token]
buildTokens str currentRow = 
  let (token, rest, newRows) = scanToken str currentRow 
  in 
    case token of 
      Just (TOKEN EOF "eof" NONE newRows) -> [fromJust token]
      Just token -> token : buildTokens rest newRows
      Nothing -> buildTokens rest newRows


-- Function scanToken: scan potential token in string
-- Input: string of lox source code, row number
-- Returns: Token if identified, modified string, row number
scanToken :: [Char] -> Int -> (Maybe Token, [Char], Int)
scanToken [] rows  = (Just (TOKEN EOF "eof" NONE (rows)), [], rows)
scanToken str rows  = 
  let c = head str
  in 
    case c of 
      -- Single charTokens
      '(' -> (Just  (TOKEN LEFT_PAREN "(" NONE rows), tail str, rows)
      ')' -> (Just (TOKEN RIGHT_PAREN ")" NONE rows), tail str, rows ) 
      '{' -> (Just (TOKEN LEFT_BRACE "{" NONE rows), tail str, rows) 
      '}' -> (Just (TOKEN RIGHT_BRACE "}" NONE rows), tail str, rows) 
      ',' -> (Just (TOKEN COMMA "," NONE rows), tail str, rows) 
      '.' -> (Just (TOKEN DOT "." NONE rows), tail str, rows) 
      '-' -> (Just (TOKEN MINUS "-" NONE rows), tail str, rows) 
      '+' -> (Just (TOKEN PLUS "+" NONE rows), tail str, rows) 
      ';' -> (Just (TOKEN SEMICOLON ";" NONE rows), tail str, rows) 
      '*' -> (Just (TOKEN STAR "*" NONE rows), tail str, rows)
      
      -- Two character tokens 
      '!' -> 
        let (_:rest) = str 
        in 
          if match' '=' rest then (Just (TOKEN BANG_EQUAL "!=" NONE rows), tail rest, rows)
          else (Just (TOKEN BANG "!" NONE rows), rest, rows)
      '='-> 
        let (_:rest) = str 
        in 
          if match' '=' rest then (Just (TOKEN EQUAL_EQUAL "==" NONE rows), tail rest, rows)
          else (Just (TOKEN EQUAL "=" NONE rows), rest, rows)
      '>' ->  
        let (_:rest) = str 
        in 
          if match' '=' rest then (Just (TOKEN GREATER_EQUAL ">=" NONE rows), tail rest, rows)
          else (Just (TOKEN GREATER ">" NONE rows), rest, rows)
      '<' -> 
        let (_:rest) = str
        in 
          if match' '=' rest then (Just (TOKEN LESS_EQUAL "<=" NONE rows), tail rest, rows)
          else (Just (TOKEN LESS "<" NONE rows), rest, rows)
      
      -- Comments or slash..
      '/' -> 
        let (_:rest) = str
        in 
          if match' '/' rest 
            then  (Nothing, removeComment str, rows)
          else (Just (TOKEN SLASH "/" NONE rows), rest, rows)
          
      -- Ignore whitespaces
      ' ' -> (Nothing, tail str, rows)
      '\r' -> (Nothing, tail str, rows)
      '\t' -> (Nothing, tail str, rows)
      
      -- Handle Linebreak
      '\n' -> (Nothing, tail str, rows+1)
      
      -- String literals
      '\"' -> tryScanString str rows 
      
      -- keywords or identifiers 
      _ -> 
        do
          if isAlpha' c 
            then 
              let keywordOrIdentifier = regexMatchAlphanumeric str
              in 
                if isKeyword keywordOrIdentifier 
                  then scanKeyword keywordOrIdentifier str rows 
                else scanIdentifier keywordOrIdentifier str rows 
          --numbers
          else if isDigit c then scanNumber str rows 

          -- non supported character..
          else error ("[line "++show rows++"] error at: "++[c]++" unexpected character ")


--------------------- HELPERS

-- Function removeComment 
-- Input: string with comment
-- Returns: modified string.
removeComment :: [Char] -> [Char]
removeComment = dropWhile (/= '\n')

-- Function scanKeyword 
-- Input: keyword - A keyword defined in tokens.hs 
--        str - string to scan 
--        rows - current row number 
-- Returns: The modified string, row number and tokenlist
scanKeyword :: [Char] -> [Char] -> Int -> (Maybe Token, [Char], Int)
scanKeyword keyword str rows = 
  let token = fromJust $ stringToKeywordToken keyword rows
  in 
    (Just token, drop (length keyword) str, rows)

-- Function scanIdentifier 
-- Input: Id -  lox identifier
--        str - string to scan 
--        rows - current row number 
-- Returns: The token, modified string, row number
scanIdentifier :: [Char] -> [Char] -> Int -> (Maybe Token, [Char], Int)
scanIdentifier id str rows  = 
  (Just (TOKEN IDENTIFIER id (ID id) rows), drop (length id) str, rows)

-- Function scanNumber 
-- Input: str - string to scan 
--        rows - current row number 
-- Returns: The token, modified string, row number
scanNumber :: [Char] -> Int -> (Maybe Token, [Char], Int)
scanNumber str rows  = 
  let number = regexMatchNum str
  in 
    (Just (TOKEN NUMBER number (NUM (read number :: Float)) rows), drop (length number) str, rows)

-- Function isAlpha' 
-- Modified implementation of isAlpha that also handles '_' 
-- Input: A character to compare
-- Returns: True if is alphanumeric or '_', false otherwise.
isAlpha' :: Char -> Bool 
isAlpha' c = isAlpha c || c == '_'

-- Function match' : Matches character with the first character of the string
-- Input: the matching character + string where first character is to be matched 
-- Returns: True if matched false otherwise
match' :: Char -> [Char] -> Bool 
match' c [] = False
match' c str = 
  let (first:rest) = str 
  in 
    first == c

-- Function tryScanString, tries to scan a string if found, throws exception on non-terminated strings 
-- Input: List of characters where first element is \"", current row number and tokenlist
-- Returns: String token if identified or error, modified string, row number.  
tryScanString :: [Char] -> Int -> (Maybe Token, [Char], Int)
tryScanString str rows = 
  let (maybeStr,newLines, lengthString) = getString str
  in 
    case maybeStr of 
      Nothing -> error ("[line "++show rows++"] error at: non terminated string")
      Just maybeStr -> 
          (Just (TOKEN STRING maybeStr (STR maybeStr) (rows+newLines)), drop lengthString str, rows+newLines)
        
--- Function getString
-- Input: List of characters where first element is \""
-- Returns: found string literal or nothing, number of newlines in string, length of string
getString :: [Char] -> (Maybe [Char], Int, Int)
getString [] = (Nothing, 0, 0)
getString str = let (first:rest) = str 
                    tuple = span (/= '\"') rest  
                in 
                  case snd tuple of 
                    "" -> (Nothing, 0, 0)
                    _ ->  (Just (fst tuple), calcNewLines $ fst tuple, 2+ length (fst tuple))



-- Function calcNewLines, calculates newlines in string
-- Input: string
-- Returns: number of newlines
calcNewLines :: [Char] -> Int 
calcNewLines [] = 0
calcNewLines str = length (filter (=='\n') str) 
  

-- Function isKeyWord
-- Returns true if input [Char] is a keyword (defined in Tokens.hs), false otherwise.
isKeyword :: [Char] -> Bool 
isKeyword [] = False 
isKeyword str = let c = head str 
                in 
                    (isAlpha c
                  &&
                    (let alpha = str =~ patAlpha
                      in
                        case stringToKeywordTokenType alpha of
                          Nothing -> False
                          _ -> True))


-- Function stringToKeywordTokenType :
-- Input: potential keyword.
-- Returns: one of the keyword tokentypes defined in Tokens.hs (if matched), or nothing.
stringToKeywordTokenType :: [Char] -> Maybe TokenType
stringToKeywordTokenType [] = Nothing 
stringToKeywordTokenType str = 
  do 
    case str of 
      "and" -> Just AND 
      "class" -> Just CLASS
      "else" -> Just ELSE 
      "false" -> Just FALSE
      "fun" -> Just FUN
      "for" -> Just FOR 
      "if" -> Just IF
      "nil" -> Just NIL 
      "or" -> Just OR 
      "print" -> Just PRINT
      "return" -> Just RETURN 
      "super" -> Just SUPER
      "this" -> Just THIS
      "true" -> Just TRUE 
      "var" -> Just VAR
      "while" -> Just WHILE
      _ -> Nothing

-- Function stringToKeywordToken :
-- Input: potential keyword. 
-- Returns: one of the keyword tokens defined in Tokens.hs (if matched), or nothing.
stringToKeywordToken :: [Char] -> Int -> Maybe Token
stringToKeywordToken str row = 
  do 
    case str of 
      "and" -> Just (TOKEN AND "and" NONE row)
      "class" -> Just (TOKEN CLASS "class" NONE row)
      "else" -> Just (TOKEN ELSE "else" NONE row)
      "false" -> Just (TOKEN FALSE "false" FALSE_LIT row)
      "fun" -> Just (TOKEN FUN "fun" NONE row)
      "for" -> Just (TOKEN FOR "for" NONE row) 
      "if" -> Just (TOKEN IF "if" NONE row)
      "nil" -> Just (TOKEN NIL "nil" NIL_LIT row)
      "or" -> Just (TOKEN OR "or" NONE row)
      "print" -> Just (TOKEN PRINT "print" NONE row)
      "return" -> Just (TOKEN RETURN "return" NONE row)
      "super" -> Just (TOKEN SUPER "super" NONE row)
      "this" -> Just (TOKEN THIS "this" NONE row)
      "true" -> Just (TOKEN TRUE "true" TRUE_LIT row)
      "var" -> Just (TOKEN VAR "var" NONE row)
      "while" -> Just (TOKEN WHILE "while" NONE row)
      _ -> Nothing

------------------------ regex pattern matching.

-- "0 fooquuxbar" =~ patAlpha :: String, will return "fooquuxbar"
patAlpha = "([a-zA-Z_][a-zA-Z_0-9]*)"

-- matches two slash followed by atleast one \n 
patComment = "(^//.*)"

-- this is for number literals, should be supporting on the form 0.1234 or 1234 or 12.34, but not .1234 etc..
patNum = "(([0-9]+[.][0-9]+)|([0-9]+))"

patSingleCharToken = "^[\\(\\)\\{\\}\\,\\.;\\+\\-\\*=<>!]"

patTwoCharToken = "^(==|!=|<=|>=)"

regexMatchComment :: [Char] -> [Char]
regexMatchComment str = str =~ patComment :: String

regexMatchNum :: [Char] -> [Char]
regexMatchNum str = str =~ patNum :: String

regexMatchAlphanumeric :: [Char] -> [Char]
regexMatchAlphanumeric str = str =~ patAlpha :: String

regexMatchCharToken :: [Char] -> [Char]
regexMatchCharToken str = str =~ patSingleCharToken :: String

regexMatchTwoCharToken :: [Char] -> [Char]
regexMatchTwoCharToken str = str =~ patTwoCharToken :: String