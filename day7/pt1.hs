import qualified Data.Map as M
import Debug.Trace (traceShowId, traceShow)
import System.Environment (getArgs)

type Point = (Int, Int)
data Instruction = At Point | From String Point | Between String String

main :: IO ()
main = do
  input <- getContents
  searchFor <- getArgs
  print $ (find (last searchFor) . parse . lines) input


find :: String -> M.Map String Instruction -> Point
find key iMap =
  findKey key iMap $ M.lookup key iMap
  where findKey _ _ (Just (At point)) = point
        findKey _ iMap (Just (From baseKey point)) = addDiff point $ findKey baseKey iMap $ M.lookup baseKey iMap
        findKey _ iMap (Just (Between keyA keyB)) = findBetween (findKey keyA iMap $ M.lookup keyA iMap) (findKey keyB iMap $ M.lookup keyB iMap)
        findKey key _ Nothing = traceShow key (0,0)


addDiff :: Point -> Point -> Point
addDiff (x, y) (dx, dy) = (x+dx, y+dy)

findBetween :: Point -> Point -> Point
findBetween (x1, y1) (x2, y2) = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)

-- Parsing

parse :: [String] -> M.Map String Instruction
parse lines =
  go (map words lines) $ M.fromList []
  where go ((point:"is":"at":coord:_):xs) acc = go xs $ M.insert point (At $ parsePoint coord) acc
        go ((point:"is":coord:"from":basePoint:_):xs) acc = go xs $ M.insert point (From basePoint $ parsePoint coord) acc
        go ((point:"is":"between":basePointA:"and":basePointB:_):xs) acc = go xs $ M.insert point (Between basePointA basePointB) acc
        go (_:xs) acc = go xs acc
        go [] acc = acc


parsePoint :: String -> Point
parsePoint s = coordListToPoint $ map parseSigned $ words [if c == ',' then ' ' else c | c <- s]

parseSigned :: String -> Int
parseSigned ('+':xs) = read xs
parseSigned xs = read xs

coordListToPoint :: [Int] -> Point
coordListToPoint (x:y:_) = (x, y)
