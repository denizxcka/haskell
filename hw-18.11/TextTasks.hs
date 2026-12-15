module TextTasks where

import System.IO
import Text.Regex.TDFA ((=~))

readUtf8 :: FilePath -> IO String
readUtf8 path = do
  h <- openFile path ReadMode
  hSetEncoding h utf8
  hGetContents h

-- 1
countLt :: String -> Int
countLt = length . filter (== '<')

-- 2
everyThird :: String -> String
everyThird s = unlines [x | (i, x) <- zip [1..] (lines s), i `mod` 3 == 0]

-- 3
extractUrls :: String -> [String]
extractUrls "" = []
extractUrls s =
  let (_, m, rest, gs) = s =~ "<[aA]([[:space:]][^>]*)?[[:space:]]+href=\"([^\"]*)\"" :: (String, String, String, [String])
  in if null m then [] else last gs : extractUrls rest

-- 4
extractHeadings :: String -> [String]
extractHeadings "" = []
extractHeadings s =
  let (_, m, rest, gs) = s =~ "<[hH][1-6][^>]*>([^<]*)</[hH][1-6]>" :: (String, String, String, [String])
  in if null m then [] else unwords (words (head gs)) : extractHeadings rest

-- 5 и 6
writeEncoded :: String -> FilePath -> String -> IO ()
writeEncoded encName path s = do
  enc <- mkTextEncoding encName
  h <- openFile path WriteMode
  hSetEncoding h enc
  hPutStr h s
  hClose h