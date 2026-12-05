import Numeric (showOct)
import Data.List (isInfixOf, nub)
import Control.Monad

import qualified Data.Text as T

main::IO ()
main = do
  input <- getLine
  print $ (solve . mapButtons . words) input

mapButtons::[String] -> [Int -> Int]
mapButtons buttons =
  go buttons []
  where go (b:bs) acc =
          let stripped = drop 1 $ init b
              elem = case stripped of
                        ('*':num) -> multiply num
                        ('/':num) -> division num
                        "oct" -> octal
                        "bksp" -> backspace
                        x
                          | "->" `isInfixOf`  x -> let (from:to) = T.splitOn (T.pack "->") $ T.pack x
                                            in replace (last $ T.unpack from) (last $ T.unpack $ last to)
                          | otherwise -> num x
          in go bs (elem:acc)
        go [] acc = acc

solve::[Int -> Int] -> Int
solve buttons =
  sum $ nub $ map f $ allCombinationsOf 3 buttons
  where f combo = foldr (\x acc -> x acc) 0 combo


allCombinationsOf::Int -> [Int -> Int] -> [[Int -> Int]]
allCombinationsOf n xs = [0..n] >>= (`replicateM` xs) -- TODO: research deeply

num::String -> Int -> Int
num button acc = (acc * (10 ^ (length button))) + (read button)::Int

multiply::String -> Int -> Int
multiply button acc = acc * (read button)::Int

division::String -> Int -> Int
division button acc = acc `div` (read button)::Int

-- Assume there chars only possible
replace::Char -> Char -> Int -> Int
replace bFrom bTo acc =
  read $ map go $ show acc
  where go d
          | d == bFrom = bTo
          | otherwise = d

octal::Int -> Int
octal acc = read $ showOct acc ""

backspace::Int -> Int
backspace acc =
  let num = init $ show acc
  in if null num then 0 else read num
