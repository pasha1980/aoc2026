{-# OPTIONS_GHC -Wno-x-partial #-}

import Debug.Trace (traceShowId, traceShow)
import Control.Applicative

main::IO ()
main = do
  input <- getContents
  print $ (solve . lines) input

solve::[[Char]] -> Int
solve lines =
  foldr (+) 0 $ go lines []
  where go (l:ls) acc =
          let
            inst = minInstructions l
          in go ls ((length inst):acc)
        go [] acc = acc

minInstructions::[Char] -> [Char]
minInstructions line =
  go line line []
  where go ('?':ls) line prev = let
          options = if null prev then allPossibleInstructions else ((++) <$> prev <*> allPossibleInstructions)
          validOptions = filter (\x -> isInstructionValid line x) options
          in if null validOptions
             then go ls line options
             else head $ traceShow line $ traceShowId validOptions
        go (l:ls) line prev = let
          options = if null prev then [[l]] else map (++[l]) prev
          validOptions = filter (\x -> isInstructionValid line x) options
          in if null validOptions
             then go ls line options
             else head $ traceShow line $ traceShowId validOptions
        go [] line _ = line


isInstructionValid::[Char] -> [Char] -> Bool
isInstructionValid line inst =
  go line $ cycle inst
  where go (l:ls) (i:is) = if (compareInstruction i l) then (go ls is) else False
        go [] _ = True

compareInstruction::Char -> Char -> Bool
compareInstruction _ '?' = True
compareInstruction i l = l == i

allPossibleInstructions::[String]
allPossibleInstructions = ["r", "o", "y", "g", "b", "v"]
