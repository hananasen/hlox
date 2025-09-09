{- 
Module      :  Main
Description :  Program that runs Lox code in an interpreter

Author  :  c19hln
Version : 1.0 
Since   : 2023-03-05
-}

module Main where 
import Parser 
import Scanner
import Interpreter
import System.IO
import System.Environment(getArgs)
import Text.Read


main :: IO()
main = 
    do 
        args <- getArgs 
        if null args then error "Expected path to File"
        else 
            do 
                file <- openFile (head args) ReadMode 
                contents <- hGetContents file 
                putStr $ interpret $ parse $ scanTokens contents