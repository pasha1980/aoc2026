-- did not worked out :((((
-- maybe I need also to notice some additional cases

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
  print $ (find (last searchFor) . parse . lines) input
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
getInstructions = M.findWithDefault []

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
  M.map (sort . nub) $ withGuesses $ withIndirectInstructions $ go (map words lines) $ M.fromList []
  where go ((key:"is":"at":coord:_):xs) acc = go xs $ addToMap key (At $ parsePoint coord) acc
        go ((key:"is":coord:"from":keyA:_):xs) acc = go xs $ addToMap key (From keyA $ parsePoint coord) acc
        go ((key:"is":"between":keyA:"and":keyB:_):xs) acc = go xs $ addToMap key (Between keyA keyB) acc
        go (_:xs) acc = go xs acc
        go [] acc = acc


withIndirectInstructions iMap =
  M.map (\directInstructions -> go iMap directInstructions []) iMap
  where go iMap (x:xs) acc =
          let indirectInstructions = filter (/= x) $ concat $ M.elems $ M.filter (\val -> x `elem` val) iMap
          in go iMap (xs ++ (nub $ indirectInstructions \\ acc)) (x:acc)
        go _ [] acc = acc

withGuesses :: M.Map String [Instruction] -> M.Map String [Instruction]
withGuesses iMap =
  let
    guesses1 = M.elems $ M.mapWithKey guessFor1 iMap
    guesses2 = M.elems $ M.mapWithKey guessFor2 iMap
  in M.unionsWith (++) $ [iMap] ++ guesses1 ++ guesses2

guessFor1 :: String -> [Instruction] -> M.Map String [Instruction]
guessFor1 key instructions =
  go key instructions $ M.fromList []
  where go key ((Between a b):rest) acc = go key rest $ M.insertWith (++) key [(Between b a)] acc
        go key (_:rest) acc = go key rest acc
        go key [] acc = acc

guessFor2 :: String -> [Instruction] -> M.Map String [Instruction]
guessFor2 key instructions =
  go key [(x, y) | x <- instructions, y <- instructions] $ M.fromList []
  where go key (((From x distance), (Between a b)):rest) acc =
          go key rest $ if x == a
                        then M.insertWith (++) b [(From key distance), (From x $ twicePoint distance)]
                             $ M.insertWith (++) x [(From b $ twicePoint $ reversePoint distance)]
                             $ acc
                        else acc
        go key (((From x distance), (TwiceAfter a b)):rest) acc =
          go key rest $ if x == b
                        then M.insertWith (++) a [(From x $ reversePoint distance)]
                             $ M.insertWith (++) x [(From a distance)]
                             $ M.insertWith (++) key [(From a $ twicePoint distance)]
                             $ acc
                        else if x == a
                             then M.insertWith (++) key [(From b $ halfPoint distance)]
                                  $ M.insertWith (++) b [(From x $ halfPoint distance), (From key $ reversePoint $ halfPoint distance)]
                                  $ M.insertWith (++) x [(From b $ reversePoint $ halfPoint distance)]
                                  $ acc
                             else acc
        -- go key (((From a aDist), (From b bDist)):rest) acc =
        --   go key rest $
        go key (_:rest) acc = go key rest acc
        go _ [] acc = acc

addToMap :: String -> Instruction -> M.Map String [Instruction] -> M.Map String [Instruction]
addToMap key (At point) acc = M.insertWith (++) key [(At point)] acc
addToMap key (From keyA point) acc =
  M.insertWith (++) key [(From keyA point)]
  $ M.insertWith (++) keyA [(From key (reversePoint point))]
  $ acc
addToMap key (Between keyA keyB) acc =
  M.insertWith (++) key [(Between keyA keyB)]
  $ M.insertWith (++) keyA [(TwiceAfter keyB key)]
  $ M.insertWith (++) keyB [(TwiceAfter keyA key)]
  $ acc

halfPoint :: Point -> Point
halfPoint (x, y) = (x `div` 2, y `div` 2)

twicePoint :: Point -> Point
twicePoint (x, y) = (2*x, 2*y)

reversePoint :: Point -> Point
reversePoint (dx, dy) = (-dx, -dy)

parsePoint :: String -> Point
parsePoint s = coordListToPoint $ map parseSigned $ words [if c == ',' then ' ' else c | c <- s]

parseSigned :: String -> Int
parseSigned ('+':xs) = read xs
parseSigned xs = read xs

coordListToPoint :: [Int] -> Point
coordListToPoint (x:y:_) = (x, y)
