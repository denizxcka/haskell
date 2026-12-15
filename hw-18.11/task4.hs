module Main where
import TextTasks

main :: IO ()
main = do
  html <- readUtf8 "L1.html"
  writeFile "headings_utf8.txt" (unlines (extractHeadings html))