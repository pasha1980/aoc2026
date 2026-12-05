import Numeric (showOct)
import Debug.Trace (traceShowId, traceShow)
import Data.List (isInfixOf, nub)
import Control.Applicative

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
  go buttons [0] 0
  where go buttons acc n =
          let result = traceShow n $ allPossibleNextAfter acc buttons
          in if (length result) == (length acc)
             then sum acc
             else go buttons result (n+1)

allPossibleNextAfter::[Int] -> [Int -> Int] -> [Int]
allPossibleNextAfter i buttons = nub $ i ++ (filter (\x -> x /= 0 && x < 10000) $ (buttons <*> i))

-- Functions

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
