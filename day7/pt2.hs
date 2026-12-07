-- did not worked out :((((
-- maybe I need also to notice cases when, let's say
-- X is between A and B
-- B is 4,2 from X
-- A is 1,0
-- so assume X = (between A (4,2) * A)
-- I'm not sure I'm handling it
-- But I don't have much time

import qualified Data.Map as M
import Debug.Trace (traceShowId, traceShow)
import System.Environment (getArgs)
import Data.List (sort, nub, (\\))
import Data.Maybe (fromMaybe)

type Point = (Int, Int)
data Instruction = At Point | From String Point | Between String String | TwiceAfter String String deriving (Ord, Eq, Show)

main :: IO ()
main = do
  input <- getContents
  searchFor <- getArgs
  print $ (find (last searchFor) . interconnect . parse . lines) input
  -- print $ getInstructions (last searchFor) $ parse $ lines input

find :: String -> M.Map String [Instruction] -> Maybe Point
find key iMap =
  findKey key iMap [] $ getInstructions key iMap
  where findKey _ _ _ ((At point):_) = Just point
        findKey key iMap dependsOn ((From baseKey point):xs) =
          if baseKey `elem` dependsOn then findKey key iMap dependsOn xs
          else case addDiff (Just point) $ findKey baseKey iMap (key:dependsOn) $ getInstructions baseKey iMap of
            Just point -> Just point
            Nothing -> findKey key iMap dependsOn xs
        findKey key iMap dependsOn ((Between keyA keyB):xs) =
          if (keyA `elem` dependsOn) || (keyB `elem` dependsOn) then findKey key iMap dependsOn xs
          else case findBetween
                (findKey keyA iMap (key:dependsOn) $ getInstructions keyA iMap)
                (findKey keyB iMap (key:dependsOn) $ getInstructions keyB iMap) of
            Just point -> Just point
            Nothing -> findKey key iMap dependsOn xs
        findKey key iMap dependsOn ((TwiceAfter keyA keyB):xs) =
          if (keyA `elem` dependsOn) || (keyB `elem` dependsOn) then findKey key iMap dependsOn xs
          else case twiceAfter
                (findKey keyA iMap (key:dependsOn) $ getInstructions keyA iMap)
                (findKey keyB iMap (key:dependsOn) $ getInstructions keyB iMap) of
            Just point -> Just point
            Nothing -> findKey key iMap dependsOn xs
        findKey key iMap _ [] = traceShow ("not found: " ++ key ++ " " ++ (show $ getInstructions key iMap)) Nothing

getInstructions :: String -> M.Map String [Instruction] -> [Instruction]
getInstructions key iMap =
  let directInstructions = M.findWithDefault [] key iMap
  in sort $ nub $ (++) directInstructions $ getIndirectInstructions directInstructions iMap

getIndirectInstructions directInstructions iMap =
  go iMap directInstructions []
  where go iMap ((Between keyA keyB):xs) acc =
          let indirectInstructions = filter (/= (Between keyB keyA)) $ filter (/= (Between keyA keyB)) $ concat $ M.elems $ M.filter (\val -> ((Between keyA keyB) `elem` val) || (Between keyB keyA) `elem` val) iMap
          in go iMap (xs ++ (nub $ indirectInstructions \\ acc)) ((Between keyA keyB):(Between keyB keyA):acc)
        go iMap (x:xs) acc =
          let indirectInstructions = filter (/= x) $ concat $ M.elems $ M.filter (\val -> x `elem` val) iMap
          in go iMap (xs ++ (nub $ indirectInstructions \\ acc)) (x:acc)
        go _ [] acc = acc

addDiff :: Maybe Point -> Maybe Point -> Maybe Point
addDiff (Just (x, y)) (Just (dx, dy)) = Just (x+dx, y+dy)
addDiff _ _ = Nothing

findBetween :: Maybe Point -> Maybe Point -> Maybe Point
findBetween (Just (x1, y1)) (Just (x2, y2)) = Just ((x1 + x2) `div` 2, (y1 + y2) `div` 2)
findBetween _ _ = Nothing

twiceAfter :: Maybe Point -> Maybe Point -> Maybe Point
twiceAfter (Just (x1, y1)) (Just (x2, y2)) = Just ((x2 * 2) - x1, (y2 * 2) - y1)
twiceAfter _ _ = Nothing

-- Parsing

parse :: [String] -> M.Map String [Instruction]
parse lines =
  M.map nub $ go (map words lines) $ M.fromList []
  where go ((key:"is":"at":coord:_):xs) acc = go xs $ addToMap key (At $ parsePoint coord) acc
        go ((key:"is":coord:"from":keyA:_):xs) acc = go xs $ addToMap key (From keyA $ parsePoint coord) acc
        go ((key:"is":"between":keyA:"and":keyB:_):xs) acc = go xs $ addToMap key (Between keyA keyB) acc
        go (_:xs) acc = go xs acc
        go [] acc = acc

addToMap :: String -> Instruction -> M.Map String [Instruction] -> M.Map String [Instruction]
addToMap key (At point) acc = M.insertWith (++) key [(At point)] acc
addToMap key (From keyA point) acc =
  M.insertWith (++) key [(From keyA point)]
  $ M.insertWith (++) keyA [(From key (reverseDiff point))]
  $ acc
addToMap key (Between keyA keyB) acc =
  M.insertWith (++) key [(Between keyA keyB)]
  $ M.insertWith (++) keyA [(TwiceAfter keyB key)]
  $ M.insertWith (++) keyB [(TwiceAfter keyA key)]
  $ acc

reverseDiff :: Point -> Point
reverseDiff (dx, dy) = (-dx, -dy)

parsePoint :: String -> Point
parsePoint s = coordListToPoint $ map parseSigned $ words [if c == ',' then ' ' else c | c <- s]

parseSigned :: String -> Int
parseSigned ('+':xs) = read xs
parseSigned xs = read xs

coordListToPoint :: [Int] -> Point
coordListToPoint (x:y:_) = (x, y)
