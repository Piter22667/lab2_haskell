module Main where


import System.Environment (getArgs)
import qualified Sequential
import qualified Parallel

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["seq"] -> Sequential.runSequential
        ["par"] -> Parallel.runParallel
        _       -> putStrLn "Usage: lab2 [seq|par]"