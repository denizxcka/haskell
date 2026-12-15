module Main where
import TextTasks

main :: IO ()
main = do
  html <- readUtf8 "L1.html"
  writeFile "every_third_line.txt" (everyThird html)