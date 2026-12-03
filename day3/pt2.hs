import Data.Tuple (swap)

main::IO ()
main = do
  input <- getContents
  print $ (countSquares . lines) input

countSquares::[[Char]] -> Int
countSquares lines =
  go 0 $ allHashes lines
  where go acc (p:ps) =
          go (acc + (go2 0 p (findHashesOnTheLine p ps)) (p:ps)) ps
        go acc [] = acc
        go2 acc pos (x:xs) allPositions =
          go2 (acc + (fromEnum $ hasRestOfASquare pos x allPositions)) pos xs allPositions
        go2 acc _ [] _ = acc

hasRestOfASquare::(Int, Int) -> (Int, Int) -> [(Int, Int)] -> Bool
hasRestOfASquare a b allPositions =
  let
    filtered = filter (\x -> a /= x && b /= x) allPositions
    thirdPos = applyDiff b $ rotateDiff $ diffPos a b
    fourthPos = applyDiff thirdPos $ rotateDiff $ diffPos b thirdPos
  in
    thirdPos `elem` allPositions && fourthPos `elem` allPositions

applyDiff::(Int, Int) -> (Int, Int) -> (Int, Int)
applyDiff (p1, p2) (d1, d2) = (p1+d1, p2+d2)

diffPos::(Int, Int) -> (Int, Int) -> (Int, Int)
diffPos (a1, a2) (b1, b2) = (b1 - a1, b2 - a2)

rotateDiff::(Int, Int) -> (Int, Int)
rotateDiff (x, y) = swap (negate x, y)

findHashesOnTheLine::(Int, Int) -> [(Int, Int)] -> [(Int,Int)]
findHashesOnTheLine pos =
  filter (\x -> x /= pos)


allHashes::[[Char]] -> [(Int, Int)]
allHashes lines =
  reverse $ go lines (0, 0) []
  where go (('#':rs):cs) (r, c) acc = go (rs:cs) (r+1, c) ((r,c):acc)
        go (('.':rs):cs) (r, c) acc = go (rs:cs) (r+1, c) acc
        go ([]:cs) (r,c) acc = go cs (0,c+1) acc
        go [] _ acc = acc
