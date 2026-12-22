module TextTasks where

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

-- Вспомогательная: проверяет, начинается ли строка с префикса без учёта регистра
startsWithCI :: String -> String -> Bool
startsWithCI prefix s = map toLower prefix `isPrefixOf` map toLower s

-- 3. Только HTTPS URL из тега <a> с атрибутом href (в любом регистре)
extractUrls :: String -> [String]
extractUrls [] = []
extractUrls s@('<':rest)
  | startsWithCI "<a" s && not (null rest) && isSpace (head (drop 1 s)) =
      let (tag, after) = break (== '>') (drop 2 s)
          urls = findHref tag
      in urls ++ extractUrls (drop 1 after)
  | otherwise = extractUrls rest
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
extractHeadings s@('<':c1:c2:rest)
  | toLower c1 == 'h' && isDigit c2 && c2 >= '1' && c2 <= '6'
    && (null rest || isSpace (head rest) || head rest == '>') =
      let afterOpen = drop 1 (dropWhile (/= '>') rest)
          (body, afterClose) = takeUntilClose c2 afterOpen
      in unwords (words body) : extractHeadings afterClose
  | otherwise = extractHeadings (c1:c2:rest)
  where
    closeTag lvl = "</h" ++ [lvl] ++ ">"
    takeUntilClose _ [] = ("", "")
    takeUntilClose lvl xs
      | startsWithCI (closeTag lvl) xs = ("", drop 5 xs)
      | otherwise =
          let (b, r) = takeUntilClose lvl (tail xs)
          in (head xs : b, r)
extractHeadings (_:xs) = extractHeadings xs

-- 5 и 6. Запись в кодировке ("CP866", "KOI8-R" или "CP1251")
writeEncoded :: String -> FilePath -> String -> IO ()
writeEncoded encName path s = do
  enc <- mkTextEncoding encName
  h <- openFile path WriteMode
  hSetEncoding h enc
  hPutStr h s
  hClose h