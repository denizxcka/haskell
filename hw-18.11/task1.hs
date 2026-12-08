module Main where

main :: IO ()
main = do
  html <- readFile "L1.html"
  print (length (filter (== '<') html))