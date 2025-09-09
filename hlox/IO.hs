import System.IO
import Text.Read
import Data.Functor 
import Scanner (scanTokens)


-- Function getFileContent, Given the path to a file, returns the files contents in a string.
-- Input: Path to file
-- Returns: List of characters 
-- TODO: be able to return contents of the file.. or rename function..
getFileContent :: [Char] -> [Char]
getFileContent [] = error "expecting filename!"
getFileContent fileName = 
    let 
    a = do 
            file <- openFile fileName ReadMode 
            contents <- hGetContents file
            print $ scanTokens contents
            hClose file 
    in 
        "finished"

printTokens :: [Char] -> IO()
printTokens [] = error "expecting filename!"
printTokens fileName = 
    do 
        file <- openFile fileName ReadMode 
        contents <- hGetContents file
        print $ scanTokens contents
        hClose file 

