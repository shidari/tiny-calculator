module Main (main) where

import System.IO (hFlush, stdout, hIsEOF, stdin)
import qualified Data.Text as T
import Calc.Interpreter (interpret)

main :: IO ()
main = do
    putStrLn "tiny-interpretulator (type an expression, Ctrl-D to quit)"
    loop

loop :: IO ()
loop = do
    putStr "> "
    hFlush stdout
    done <- hIsEOF stdin
    if done
        then putStrLn "\nBye!"
        else do
            line <- getLine
            if null line
                then loop
                else do
                    putStrLn $ interpret (T.pack line)
                    loop
