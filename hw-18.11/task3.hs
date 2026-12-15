module Main where
import TextTasks

main :: IO ()
main = do
  html <- readUtf8 "L1.html"
  writeFile "urls.txt" (unlines (extractUrls html))