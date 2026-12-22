module TextTasks where

import Data.Char (toLower)
import System.IO
import Text.Regex.TDFA ((=~))

readUtf8 :: FilePath -> IO String
readUtf8 path = do
  h <- openFile path ReadMode
  hSetEncoding h utf8
  hGetContents h

-- 1. Количество '<'
countLt :: String -> Int
countLt = length . filter (== '<')

-- 2. Каждая третья строка
everyThird :: String -> String
everyThird s = unlines [x | (i, x) <- zip [1..] (lines s), i `mod` 3 == 0]

-- 3. Только HTTPS URL из тега <a> с атрибутом href (в любом регистре)
extractUrls :: String -> [String]
extractUrls "" = []
extractUrls s =
  let pat = "<[aA]([[:space:]][^>]*)?[[:space:]]+[hH][rR][eE][fF]=\"([hH][tT][tT][pP][sS]://[^\"]*)\""
      (_, m, rest, gs) = s =~ pat :: (String, String, String, [String])
  in if null m then [] else last gs : extractUrls rest

-- 4. Заголовки h1-h6 (включая многострочные)
extractHeadings :: String -> [String]
extractHeadings "" = []
extractHeadings s =
  let pat = "<[hH][1-6][^>]*>([^<]*)</[hH][1-6]>"
      (_, m, rest, gs) = s =~ pat :: (String, String, String, [String])
  in if null m then [] else unwords (words (head gs)) : extractHeadings rest

-- 5 и 6. Запись в кодировке ("CP866", "KOI8-R" или "CP1251")
writeEncoded :: String -> FilePath -> String -> IO ()
writeEncoded encName path s = do
  enc <- mkTextEncoding encName
  h <- openFile path WriteMode
  hSetEncoding h enc
  hPutStr h s
  hClose h