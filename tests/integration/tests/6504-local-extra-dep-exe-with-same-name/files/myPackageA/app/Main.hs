module Main where

import           Lib ( greeting )

main :: IO ()
main = putStrLn ("A: " ++ greeting)
