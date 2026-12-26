module Main where

import System.IO
import TextTasks

check :: (Eq a, Show a) => String -> a -> a -> IO ()
check name expected actual =
  if expected == actual
    then putStrLn ("OK: " ++ name)
    else error ("FAIL в тесте '" ++ name ++ "': ждали " ++ show expected ++ ", получили " ++ show actual)

readBytes :: FilePath -> IO [Int]
readBytes path = do
  h <- openBinaryFile path ReadMode
  content <- hGetContents h
  let codes = map fromEnum content
  length codes `seq` hClose h
  return codes

main :: IO ()
main = do
  -- 1. Подсчёт '<'
  check "countLt пример" 3 (countLt "<a><b><c>")
  html <- readUtf8 "L1.html"
  check "countLt L1.html" 246 (countLt html)

  -- 2. Каждая третья строка
  check "everyThird" "c\nf\n" (everyThird "a\nb\nc\nd\ne\nf\ng\n")

  -- 3. Только тег <a>, атрибут href в любом регистре, только https://, кириллица и несколько ссылок
  let sampleLinks =
        "<area href=\"https://example.org/a\">"
        ++ "<a data-href=\"https://example.org/b\">"
        ++ "<a href=\"http://bad.example/\">"
        ++ "<A HREF=\"https://ok.example/путь\">ссылка1</a>"
        ++ "<a href=\"https://second.example/мир\">ссылка2</a>"
  check "extractUrls фильтр и кириллица"
    ["https://ok.example/путь", "https://second.example/мир"]
    (extractUrls sampleLinks)

  -- 4. Заголовки с переносом строки, кириллицей и игнорированием незакрытого тега
  let sampleHeadings = "<h2>Привет\nмир</h2><h3>Второй</h3><h2>Unclosed"
  check "extractHeadings переносы и кириллица"
    ["Привет мир", "Второй"]
    (extractHeadings sampleHeadings)

  -- 5. CP866 для "Ёж" ('Ё' = 240, 'ж' = 166)
  writeEncoded "CP866" "test_cp866.tmp" "Ёж"
  bytes866 <- readBytes "test_cp866.tmp"
  check "CP866 байты" [240, 166] bytes866

  -- 6a. KOI8-R для "Ёж" ('Ё' = 179, 'ж' = 214)
  writeEncoded "KOI8-R" "test_koi8r.tmp" "Ёж"
  bytesKoi8 <- readBytes "test_koi8r.tmp"
  check "KOI8-R байты" [179, 214] bytesKoi8

  -- 6b. CP1251 для "Ёж" ('Ё' = 168, 'ж' = 230)
  writeEncoded "CP1251" "test_cp1251.tmp" "Ёж"
  bytes1251 <- readBytes "test_cp1251.tmp"
  check "CP1251 байты" [168, 230] bytes1251

  putStrLn "Все тесты успешно пройдены!"