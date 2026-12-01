import Data.List (sortOn)
import Data.Map (fromListWith, toList)

main::IO ()
main = do
  input <- getContents
  putStrLn $ (show . multiply . threeLessCommon . toInts . lines) input

toInts::[String] -> [Int]
toInts = map read

multiply::[Int] -> Int
multiply = foldr (*) 1

threeLessCommon::[Int] -> [Int]
threeLessCommon =
  map fst .
  take 3 .
  sortOn snd .
  toList .
  fromListWith (+) .
  foldl (\acc x -> (x, 1):acc) []
