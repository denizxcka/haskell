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
  check "countLt пример" 3 (countLt "<a><b><c>")
  html <- readUtf8 "L1.html"
  check "countLt L1.html" 8 (countLt html)

  check "everyThird" "c\nf\n" (everyThird "a\nb\nc\nd\ne\nf\ng\n")

  let sampleLinks = "<area href=\"https://example.org/a\"><a data-href=\"https://example.org/b\"><A HREF=\"https://ok.org\">"
  check "extractUrls фильтр" ["https://ok.org"] (extractUrls sampleLinks)

  let sampleHeadings = "<h1>Заголовок\n  с переносом</h1><H3>Ещё\r\nодин</H3>"
  check "extractHeadings переносы" ["Заголовок с переносом", "Ещё один"] (extractHeadings sampleHeadings)

  writeEncoded "CP866" "test_cp866.tmp" "Ёж"
  bytes866 <- readBytes "test_cp866.tmp"
  check "CP866 байты" [240, 166] bytes866

  writeEncoded "KOI8-R" "test_koi8r.tmp" "Ёж"
  bytesKoi8 <- readBytes "test_koi8r.tmp"
  check "KOI8-R байты" [179, 214] bytesKoi8

  putStrLn "Все тесты успешно пройдены!"