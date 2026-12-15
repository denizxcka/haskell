module Main where
import TextTasks

main :: IO ()
main = do
  html <- readUtf8 "L1.html"
  writeEncoded "CP866" "headings_cp866.txt" (unlines (extractHeadings html))