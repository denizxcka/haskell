module Main where

main :: IO ()
main = do
  html <- readFile "L1.html"
  let thirdLines = [line | (i, line) <- zip [1 ..] (lines html), i `mod` 3 == 0]
  writeFile "every_third_line.txt" (unlines thirdLines)