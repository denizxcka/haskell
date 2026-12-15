module Main where
import TextTasks

main :: IO ()
main = do
  html <- readUtf8 "L1.html"
  print (countLt html)