module Main where

import Data.Char
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)
import Vigenere

rotStdin :: Int -> IO ()
rotStdin n = do
  input <- getContents
  if all isAscii input
    then putStr $ rot n input
    else usage
  where
    rot :: Int -> String -> String
    rot x = map rotChar
      where
        rotChar c
          | isUpper c = rotCase 'A' c
          | isLower c = rotCase 'a' c
          | otherwise = c
        rotCase base c = chr $ ord base + (ord c - ord base + x) `mod` 26

usage :: IO ()
usage = do
  hPutStrLn stderr "usage: rot [n]"
  exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    [a1, a2] -> putStrLn (vig a1 a2)
    _ -> usage

--   case args of
--     [] -> rotStdin 13
--     [x] -> maybe usage rotStdin (readMaybe x)
--     _ -> usage
