-- Basically doing the same, but a little bit more optimized
-- Since on a large line it handles memory really poor
{-# OPTIONS_GHC -Wno-x-partial #-}

import Debug.Trace (traceShowId, traceShow)
import Control.Applicative

main::IO ()
main = do
  input <- getContents
  print $ (solve . concat . lines) input

solve::[Char] -> Int
solve line =
  length $ minInstructions line

minInstructions::[Char] -> [Char]
minInstructions line =
  go line []
  where go (l:ls) prev = let
          prevFull = prev ++ [l]
          validOptions = filter (\x -> isInstructionValid ls x) $ instructionOptions prevFull
          in if null validOptions
             then go ls prevFull
             else head $ traceShowId validOptions
        go [] prev = prev

instructionOptions::String -> [String]
instructionOptions part =
  go part []
  where go ('?':ps) [] = go ps allPossibleInstructions
        go (p:ps) [] = go ps [[p]]
        go ('?':ps) acc =
          go ps $ (++) <$> acc <*> allPossibleInstructions
        go (l:ps) acc =
          go ps $ map (++[l]) acc
        go [] acc = acc


isInstructionValid::[Char] -> [Char] -> Bool
isInstructionValid line inst =
  go line $ cycle $ traceShowId inst
  where go (l:ls) (i:is) = if (compareInstruction i l) then (go ls is) else False
        go [] _ = True

compareInstruction::Char -> Char -> Bool
compareInstruction _ '?' = True
compareInstruction i l = l == i

allPossibleInstructions::[String]
allPossibleInstructions = ["r", "o", "y", "g", "b", "v"]
