module Main where

import Person

main :: IO ()
main = do
  writeFile "person2.txt" (toKV p1)
  content <- readFile "person2.txt"
  let p2 = fromKV content
  print p2
  print (p1 == p2)