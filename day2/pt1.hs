
main::IO ()
main = do
  program <- getLine
  print $ pathLen program

pathLen::[Char] -> Int
pathLen prog =
  go 0 prog (drop 1 waypoints)
  where go acc (p:ps) (w:ws) = go (acc+1) (if w == p then ps else (p:ps)) ws
        go acc [] _ = acc

waypoints::[Char]
waypoints = cycle "roygbv"
