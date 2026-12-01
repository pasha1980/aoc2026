import Data.List (sortOn)
import Data.Map (fromListWith, toList)

main::IO ()
main = do
  input <- getContents
  putStrLn $ (show . multiply . threeMostCommon . toInts . lines) input

toInts::[String] -> [Int]
toInts = map read

multiply::[Int] -> Int
multiply = foldr (*) 1

threeMostCommon::[Int] -> [Int]
threeMostCommon =
  map fst .
  take 3 .
  reverse .
  sortOn snd .
  toList .
  fromListWith (+) .
  foldl (\acc x -> (x, 1):acc) []
