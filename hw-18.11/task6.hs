module Main where
import TextTasks

main :: IO ()
main = do
  html <- readUtf8 "L1.html"
  writeEncoded "KOI8-R" "headings_koi8r.txt" (unlines (extractHeadings html))