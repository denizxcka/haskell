module TextTasks where

import Control.Exception (SomeException, try)
import System.IO
import Text.Regex.PCRE ((=~))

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

-- 3. Только HTTPS URL из тега <a> с атрибутом href (регулярное выражение PCRE)
extractUrls :: String -> [String]
extractUrls "" = []
extractUrls s =
  let pat = "(?i)<a\\b[^>]*\\s+href=\"(https://[^\"]*)\""
      (_, m, rest, gs) = s =~ pat :: (String, String, String, [String])
  in case gs of
       (url:_) | not (null m) -> url : extractUrls rest
       _                      -> []

-- 4. Заголовки h1-h6 (включая многострочные и только закрытые теги)
extractHeadings :: String -> [String]
extractHeadings "" = []
extractHeadings s =
  let pat = "(?is)<h([1-6])\\b[^>]*>(.*?)</h\\1>"
      (_, m, rest, gs) = s =~ pat :: (String, String, String, [String])
  in case gs of
       (_:body:_) | not (null m) -> unwords (words body) : extractHeadings rest
       _                         -> []

-- 5 и 6. Запись в кодировке ("CP866", "KOI8-R" / "CP20866" или "CP1251")
writeEncoded :: String -> FilePath -> String -> IO ()
writeEncoded encName path s = do
  enc <- getEncoding encName
  h <- openFile path WriteMode
  hSetEncoding h enc
  hPutStr h s
  hClose h
  where
    getEncoding "KOI8-R" = do
      res <- try (mkTextEncoding "KOI8-R") :: IO (Either SomeException TextEncoding)
      case res of
        Right e -> return e
        Left _  -> mkTextEncoding "CP20866"
    getEncoding name = mkTextEncoding name