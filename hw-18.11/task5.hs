module Main where

import GHC.IO.Encoding (mkTextEncoding)
import System.IO

main :: IO ()
main = do
  text <- readFile "headings_utf8.txt"
  enc <- mkTextEncoding "CP866//TRANSLIT"
  h <- openFile "headings_cp866.txt" WriteMode
  hSetEncoding h enc
  hPutStr h text
  hClose h