module Main where

import Person

main :: IO ()
main = do
  writeFile "person1.txt" (show p1)
  content <- readFile "person1.txt"
  let p2 = read content :: Person
  print p2
  print (p1 == p2)