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
          go2 (acc + (fromEnum $ hasRestOfASquare x pos allPositions)) pos xs allPositions
        go2 acc _ [] _ = acc

hasRestOfASquare::(Int, Int) -> (Int, Int) -> [(Int, Int)] -> Bool
hasRestOfASquare a b allPositions =
  let filtered = filter (\x -> a /= x && b /= x) allPositions
  in
    (((snd a) - (snd b) + (fst b)), (snd b)) `elem` filtered
        && (((snd a) - (snd b) + (fst a)), (snd a)) `elem` filtered

findHashesOnTheLine::(Int, Int) -> [(Int, Int)] -> [(Int,Int)]
findHashesOnTheLine pos =
  filter (\x -> x /= pos && (fst x) == (fst pos))


allHashes::[[Char]] -> [(Int, Int)]
allHashes lines =
  reverse $ go lines (0, 0) []
  where go (('#':rs):cs) (r, c) acc = go (rs:cs) (r+1, c) ((r,c):acc)
        go (('.':rs):cs) (r, c) acc = go (rs:cs) (r+1, c) acc
        go ([]:cs) (r,c) acc = go cs (0,c+1) acc
        go [] _ acc = acc
