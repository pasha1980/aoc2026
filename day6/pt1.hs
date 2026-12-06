import qualified Data.Map as M
import qualified Data.Text as T
import Data.List (sortOn, (\\))
import Debug.Trace (traceShowId, traceShow)

main :: IO ()
main = do
  input <- getContents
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


solve :: M.Map Int [Int] -> Int
solve iMap =
  clear iMap $ M.keys $ M.filter (\x -> (length x) /= 4) iMap
  where clear iMap except =
          let
            rest = (M.keys iMap) \\ except
          in if (length rest) == 1
          then last rest
          else clear iMap (except ++ (M.keys $ M.filterWithKey (\key val -> (any (`elem` except) val) && (notElem key except)) iMap))


toInts :: M.Map T.Text [T.Text] -> M.Map Int [Int]
toInts =
  M.mapKeys (\x -> read $ T.unpack x) . M.map (\x -> map (\y -> read $ T.unpack y) x)
