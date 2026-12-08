module Main where

import Person

main :: IO ()
main = do
  print ((read (show p1) :: Person) == p1)

  print (fromKV (toKV p1) == p1)

  let shuffled = "weight = 20.5\nname = \"Winnie the Pooh\"\nage = 7\n"
  print (fromKV shuffled == p1)