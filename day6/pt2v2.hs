-- also did not worked out :(((((((((((


import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Text as T
import Data.List (sortOn, find, nub)
import System.Environment (getArgs)
import Debug.Trace (traceShowId, traceShow)
import Data.Maybe (fromMaybe)

type Point = (Int, Int)
type Graph = M.Map Int [Int]

main :: IO ()
main = do
  input <- getContents
  searchFor <- getArgs
  print $ (solve . toInts . buildMap . map T.pack . words) input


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


solve iMap =
  makeReal $ last $ take 1 $ filter validateKnownPoints $ map (fromMaybe [] . buildSquareFrom iMap) $ allStartingPoints iMap

makeReal :: [(Int, Point)] -> [(Int, Point)]
makeReal square =
  let (controlK,controlP) = last $ M.toList knownPoints
      diff = diffBetween controlP $ snd $ fromMaybe (0, (0,0)) $ find ((==) controlK . fst) square
  in map (\(key,cord) -> (key,(applyDiff cord diff))) square

validateKnownPoints :: [(Int, Point)] -> Bool
validateKnownPoints square =
  ((==) 1 . length . nub . filter (/= (0,0)) . map diffs) square
  where diffs (key, cord) = if M.member key knownPoints
          then diffBetween cord $ fromMaybe (0,0) $ M.lookup key knownPoints
          else (0,0)

applyDiff :: Point -> Point -> Point
applyDiff (x, y) (dx, dy) = (x + dx, y + dy)

diffBetween :: Point -> Point -> Point
diffBetween (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)

allStartingPoints :: Graph -> [[(Int, Point)]]
allStartingPoints iMap =
  [ [(y, (1, 0)), (x, (0, 0))]
    | x <- M.keys $ M.filter ((== 2) . length) iMap
    , y <- M.keys $ M.filter (\v -> length v == 3 && x `elem` v) iMap
    ]

knownPoints :: M.Map Int Point
-- knownPoints = M.fromList [(1, (47,30)), (2, (29,59)), (3, (56,35))]
knownPoints = M.fromList [(1, (11, 20)), (2, (10, 22)), (3, (12, 20))] -- For test-input.txt

toInts :: M.Map T.Text [T.Text] -> M.Map Int [Int]
toInts =
  M.mapKeys (\x -> read $ T.unpack x) . M.map (\x -> map (\y -> read $ T.unpack y) x)


--- generated
buildSquareFrom :: Graph -> [(Int, Point)] -> Maybe [(Int, Point)]
buildSquareFrom g [(ia, (xa, ya)), (ib, (xb, yb))] = do
  let row0 = ia : walk ia ib
      n    = length row0
  rows <- grow (S.fromList row0) row0 (n - 1)
  let (dx, dy) = (xb - xa, yb - ya)   -- step along a row
      (nx, ny) = (-dy, dx)            -- step to the next row (left of a -> b)
  Just [ (i, (xa + j * dx + r * nx, ya + j * dy + r * ny))
       | (r, row) <- zip [0 ..] rows
       , (j, i)   <- zip [0 ..] row ]
  where
    nbrs i = M.findWithDefault [] i g

    -- walk along the first side: a, b, ... until the corner
    walk prev cur = cur : maybe [] (walk cur) (forward prev cur)

    -- the neighbour of `cur` that continues the straight line prev -> cur.
    -- A sideways neighbour shares 2 neighbours with prev, a straight one only `cur`.
    forward prev cur = find straight (nbrs cur)
      where
        straight c = c /= prev && filter (`elem` nbrs prev) (nbrs c) == [cur]

    -- build the remaining rows: each node's only unseen neighbour is the node
    -- in the next row
    grow _ row 0 = Just [row]
    grow seen row k = do
      next <- mapM (\x -> find (`S.notMember` seen) (nbrs x)) row
      rest <- grow (S.union seen (S.fromList next)) next (k - 1)
      Just (row : rest)
buildSquareFrom _ _ = Nothing
