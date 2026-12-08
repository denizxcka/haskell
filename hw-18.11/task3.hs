module Main where

import Text.Regex.PCRE

main :: IO ()
main = do
  html <- readFile "L1.html"
  let matches = html =~ "<a[^>]*href=\"(https://[^\"]+)\"" :: [[String]]
  writeFile "urls.txt" (unlines [url | [_, url] <- matches])