-- did not worked out :(((


import qualified Data.Map as M
import qualified Data.Text as T
import System.Environment (getArgs)
import Debug.Trace (traceShowId, traceShow)

main :: IO ()
main = do
  input <- getContents
  searchFor <- getArgs
  print $ (whereLocated (read $ last searchFor) . toInts . buildMap . map T.pack . words) input
  -- print $ distance 2026 1 $ (toInts . buildMap . map T.pack . words) input


buildMap :: [T.Text] -> M.Map T.Text [T.Text]
buildMap lines =
  go lines $ M.fromList []
  where go (l:ls) acc =
          let
            (first:rest) = T.splitOn (T.pack "-") l
            each = T.splitOn (T.pack ",") $ last rest
            accWithFirst = M.insertWith (++) first each acc
            accWithEachRest = M.unionWith (++) accWithFirst $ M.fromList $ map (\x -> (x, [first])) each
          in go ls accWithEachRest
        go [] acc = acc

whereLocated :: Int -> M.Map Int [Int] -> [(Int, Int)]
whereLocated key iMap =
  guess key iMap [] $ allPossibleCoordinates key iMap
  where guess key iMap acc (x:xs) =
          if mAll (\k y -> (uncurry (+) $ diffCoordinates x y) == (distance key k iMap)) knownPoints
          then guess key iMap (x:acc) xs
          else guess key iMap acc $ traceShow x xs
        guess _ _ acc [] = acc

mAll :: (k -> a -> Bool) -> M.Map k a -> Bool
mAll f m = M.foldrWithKey (\k x acc -> (f k x) && acc) True m

diffCoordinates :: (Int, Int) -> (Int, Int) -> (Int, Int)
diffCoordinates (x1, y1) (x2, y2) = (abs (x1 - x2), abs (y1 - y2))

allPossibleCoordinates :: Int -> M.Map Int [Int] -> [(Int, Int)]
allPossibleCoordinates t iMap =
  let minV = uncurry min $ minimum $ M.mapWithKey (\k (x,y) -> ((x - (distance t k iMap)), (y - (distance t k iMap)))) knownPoints
      maxV = uncurry max $ maximum $ M.mapWithKey (\k (x,y) -> ((x + (distance t k iMap)), (y + (distance t k iMap)))) knownPoints
  in [(x, y) | x <- [minV..maxV], y <- [minV..maxV]]

distance :: Int -> Int -> M.Map Int [Int] -> Int
distance from to iMap =
  go iMap to 1 [] from
  where go iMap to n except from =
          let
            rels = M.findWithDefault [] from iMap
            filtered = filter (\x -> notElem x except) rels
          in if to `elem` rels then n
          else if null filtered then n
          else minimum $ map (go iMap to (n+1) (from:except)) $ filtered

knownPoints :: M.Map Int (Int, Int)
knownPoints = M.fromList [(1, (47,30)), (2, (29,59)), (3, (56,35))]
-- knownPoints = M.fromList [(1, (11, 20)), (2, (10, 22)), (3, (12, 20))] -- For test-input.txt

toInts :: M.Map T.Text [T.Text] -> M.Map Int [Int]
toInts =
  M.mapKeys (\x -> read $ T.unpack x) . M.map (\x -> map (\y -> read $ T.unpack y) x)
