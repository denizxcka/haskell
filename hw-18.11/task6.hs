module Main where
import TextTasks

main :: IO ()
main = do
  html <- readUtf8 "L1.html"
  let content = unlines (extractHeadings html)
  writeEncoded "KOI8-R" "headings_koi8r.txt" content
  writeEncoded "CP1251" "headings_cp1251.txt" content