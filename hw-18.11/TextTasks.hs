module TextTasks where

import Control.Exception (SomeException, try)
import Data.Char (isDigit, isSpace, toLower)
import Data.List (isPrefixOf)
import System.IO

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

-- Проверка префикса без учёта регистра
startsWithCI :: String -> String -> Bool
startsWithCI prefix s = map toLower prefix `isPrefixOf` map toLower s

-- 3. Только HTTPS URL из тега <a> с атрибутом href (в любом регистре)
extractUrls :: String -> [String]
extractUrls [] = []
extractUrls ('<':a:sp:rest)
  | toLower a == 'a' && isSpace sp =
      let (tag, after) = break (== '>') rest
      in findHref tag ++ extractUrls (drop 1 after)
  where
    findHref [] = []
    findHref t@(c:cs)
      | isSpace c = findHref (dropWhile isSpace cs)
      | startsWithCI "href=\"" t =
          let val = takeWhile (/= '"') (drop 6 t)
          in [val | startsWithCI "https://" val]
      | otherwise = findHref (dropWhile (not . isSpace) cs)
extractUrls (_:xs) = extractUrls xs

-- 4. Заголовки h1-h6 (включая многострочные)
extractHeadings :: String -> [String]
extractHeadings [] = []
extractHeadings ('<':h:lvl:rest)
  | toLower h == 'h' && isDigit lvl && lvl >= '1' && lvl <= '6'
    && isTagEnd rest =
      let afterOpen = drop 1 (dropWhile (/= '>') rest)
          (body, afterClose) = takeUntilClose lvl afterOpen
      in unwords (words body) : extractHeadings afterClose
  where
    isTagEnd [] = True
    isTagEnd (c:_) = isSpace c || c == '>'

    closeTag c = "</h" ++ [c] ++ ">"
    takeUntilClose _ [] = ("", "")
    takeUntilClose c xs@(x:restXs)
      | startsWithCI (closeTag c) xs = ("", drop 5 xs)
      | otherwise =
          let (b, r) = takeUntilClose c restXs
          in (x : b, r)
extractHeadings (_:xs) = extractHeadings xs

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