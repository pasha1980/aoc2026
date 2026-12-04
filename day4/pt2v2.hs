-- Optimized the optimized. Previous version took more that 2 hours to handle input.txt
-- This take 2 minutes

import Debug.Trace (traceShowId, traceShow)
import Data.List (stripPrefix)
import Data.Maybe (fromMaybe)
import Control.Applicative

main::IO ()
main = do
  input <- getContents
  print $ (solve . concat . lines) input

solve::[Char] -> Int
solve line =
  length $ traceShowId $ minInstructions line

minInstructions::[Char] -> [Char]
minInstructions line =
  go line [1..(length line)]
  where go line (n:ns) =
          let
            substr = take n line
          in if isInstructionValid line substr
          then substr else go line ns
        go line [] = line

isInstructionValid::[Char] -> [Char] -> Bool
isInstructionValid line inst =
  go line inst inst
  where go (l:ls) ('?':is) fullInst = go ls is $ replaceBeforeSuffix l is fullInst
        go (l:ls) (i:is) fullInst = if (compareInstruction i l) then go ls is fullInst else False
        go (l:ls) [] fullInst = go (l:ls) fullInst fullInst
        go [] _ fullInst = True

compareInstruction::Char -> Char -> Bool
compareInstruction '?' _ = True
compareInstruction _ '?' = True
compareInstruction i l = l == i

replaceBeforeSuffix x suffix =
  (++(x:suffix)) . init . trimSuffix suffix


trimSuffix :: Eq a => [a] -> [a] -> [a]
trimSuffix suffix xs =
  fromMaybe xs $ reverse <$> stripPrefix (reverse suffix) (reverse xs)
