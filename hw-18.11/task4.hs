module Main where

import Text.Regex.PCRE

main :: IO ()
main = do
  html <- readFile "L1.html"
  let matches = html =~ "(?is)<h[1-6][^>]*>(.*?)</h[1-6]>" :: [[String]]
  writeFile "headings_utf8.txt" (unlines [title | [_, title] <- matches])