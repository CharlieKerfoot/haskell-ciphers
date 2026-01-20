module Vigenere where

import Data.Char

vig :: String -> String -> String
vig [] txt = txt
vig key txt = zipWith rot (cycle (map shift ks)) txt
  where
    (op, ks) =
      case key of
        '-' : rest -> ((-), rest)
        _ -> ((+), key)
    shift x
      | isUpper x = ord x - ord 'A'
      | isLower x = ord x - ord 'a'
      | otherwise = 0
    rot n x
      | isUpper x = rotCase 'A' x
      | isLower x = rotCase 'a' x
      | otherwise = x
      where
        rotCase base c = chr $ ord base + ((ord c - ord base) `op` n) `mod` 26
