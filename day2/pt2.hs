import Data.List (sort)

main::IO ()
main = do
  program <- getLine
  print $ (pathLen . reorderPath . map wayPointFromChar) program

data WayPoint = O | Y | G | B | V | R deriving (Eq, Ord, Show)

wayPointFromChar::Char -> WayPoint
wayPointFromChar 'o' = O
wayPointFromChar 'y' = Y
wayPointFromChar 'g' = G
wayPointFromChar 'b' = B
wayPointFromChar 'v' = V
wayPointFromChar 'r' = R

reorderPath::[WayPoint] -> [WayPoint]
reorderPath = reverse . sort

pathLen::[WayPoint] -> Int
pathLen prog =
  go 0 prog (drop 1 waypoints)
  where go acc (p:ps) (w:ws) = go (acc+1) (if w == p then ps else (p:ps)) ws
        go acc [] _ = acc

waypoints::[WayPoint]
waypoints = cycle [R, O, Y, G, B, V]
