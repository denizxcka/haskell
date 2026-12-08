module Person where

import Data.List (sort)

data Person = Person {name :: String, age :: Int, weight :: Double}
  deriving (Eq, Show, Read)

p1 :: Person
p1 = Person "Winnie the Pooh" 7 20.5

toKV :: Person -> String
toKV (Person n a w) = unlines ["name = " ++ show n, "age = " ++ show a, "weight = " ++ show w]

fromKV :: String -> Person
fromKV s =
  let [a, n, w] = map (drop 2 . dropWhile (/= '=')) (sort (lines s))
   in Person (read n) (read a) (read w)