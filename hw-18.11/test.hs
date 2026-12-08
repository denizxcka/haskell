module Main where

import Text.Regex.PCRE

countBrackets :: String -> Int
countBrackets s = length (filter (== '<') s)

everyThird :: [String] -> [String]
everyThird xs = [x | (i, x) <- zip [1 ..] xs, i `mod` 3 == 0]

getUrls :: String -> [String]
getUrls s = [u | [_, u] <- s =~ "<a[^>]*href=\"(https://[^\"]+)\"" :: [[String]]]

getHeadings :: String -> [String]
getHeadings s = [h | [_, h] <- s =~ "(?is)<h[1-6][^>]*>(.*?)</h[1-6]>" :: [[String]]]

main :: IO ()
main = do
  let html = "<html>\n<body>\n<h1>Title</h1>\n<a href=\"https://ya.ru\">Link</a>\n</body>\n</html>"
  print (countBrackets html == 10)
  print (everyThird (lines html) == ["<h1>Title</h1>", "</html>"])
  print (getUrls html == ["https://ya.ru"])
  print (getHeadings html == ["Title"])