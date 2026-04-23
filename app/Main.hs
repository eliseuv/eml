module Main (main) where

import MyLib qualified (ENum (..), drawEFunc, euler)

main :: IO ()
main = do
  putStrLn "Hello, Haskell!"
  putStrLn $ MyLib.drawEFunc MyLib.euler
