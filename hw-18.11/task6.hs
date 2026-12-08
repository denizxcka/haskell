module Main where

import GHC.IO.Encoding (mkTextEncoding)
import System.IO

saveAs :: String -> FilePath -> String -> IO ()
saveAs encName path text = do
  enc <- mkTextEncoding (encName ++ "//TRANSLIT")
  h <- openFile path WriteMode
  hSetEncoding h enc
  hPutStr h text
  hClose h

main :: IO ()
main = do
  text <- readFile "headings_utf8.txt"
  saveAs "CP1251" "headings_cp1251.txt" text
  saveAs "CP20866" "headings_koi8r.txt" text  