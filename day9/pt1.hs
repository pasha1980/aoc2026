import Data.Foldable (for_)
import qualified Data.Map as M
import Data.List (intersect, intercalate)
import Debug.Trace (traceShowId, traceShow, trace, traceWith)

main :: IO ()
main = do
	input <- getContents
	print $ cost $ deduceFull $ toGrid $ lines input

type Position = (Int, Int)
type Grid = M.Map Position Tile

data Tile = Unknown | Known Char | Obstruction deriving (Eq, Show)
data Direction = Left' | Right' | Down | Up deriving (Eq, Show)

-- Cost

cost :: Grid -> Int
cost grid = 
	M.foldr (+) 0 $ M.mapWithKey f grid
	where f pos tile = (positionFactor pos) * (costOfTile tile)


positionFactor :: Position -> Int
positionFactor (row, column) = 1 + row * 1 + column * 1000

costOfTile :: Tile -> Int
costOfTile (Known '|') = 2
costOfTile (Known '-') = 3
costOfTile (Known 'F') = 5
costOfTile (Known '7') = 7
costOfTile (Known 'L') = 11
costOfTile (Known 'J') = 13
costOfTile _ = 0

-- Deducing

deduceFull :: Grid -> Grid
deduceFull = converge deduce

deduce :: Grid -> Grid
deduce grid = 
	printGridId $ M.mapWithKey (f grid) grid
	where 	f grid position Unknown = guessUnknown grid position
		f _ _ tile = tile

guessUnknown :: Grid -> Position -> Tile
guessUnknown grid position = 
	let guessed = intersectAll $ map (\dir -> guess dir $ lookupTile grid position dir) allDirections
	in if (length guessed) == 1 then guessed !! 0 else Unknown

lookupTile :: Grid -> Position -> Direction -> Tile
lookupTile grid (row, column) Up = M.findWithDefault Obstruction (row-1, column) grid
lookupTile grid (row, column) Down = M.findWithDefault Obstruction (row+1, column) grid
lookupTile grid (row, column) Right' = M.findWithDefault Obstruction (row, column+1) grid
lookupTile grid (row, column) Left' = M.findWithDefault Obstruction (row, column-1) grid

guess :: Direction -> Tile -> [Tile]
guess _ Unknown = allTiles
guess Left' Obstruction = [Known '|', Known 'L', Known 'F']
guess Right' Obstruction = [Known '|', Known 'J', Known '7']
guess Up Obstruction = [Known '-', Known 'F', Known '7']
guess Down Obstruction = [Known '-', Known 'L', Known 'J']
guess Left' (Known '-') = [Known '-', Known '7', Known 'J']
guess Right' (Known '-') = [Known '-', Known 'F', Known 'L']
guess Up (Known '-') = [Known '-', Known 'F', Known '7']
guess Down (Known '-') = [Known '-', Known 'L', Known 'J']
guess Left' (Known '|') = [Known '|', Known 'F', Known 'L']
guess Right' (Known '|') = [Known '|', Known '7', Known 'J']
guess Up (Known '|') = [Known '|', Known 'J', Known 'L']
guess Down (Known '|') = [Known '|', Known '7', Known 'F']
guess Left' (Known 'F') = [Known '-', Known 'J', Known '7']
guess Right' (Known 'F') = [Known '|', Known '7', Known 'J']
guess Up (Known 'F') = [Known '|', Known 'J', Known 'L']
guess Down (Known 'F') = [Known '-', Known 'L', Known 'J']
guess Left' (Known 'J') = [Known '|', Known 'F', Known 'L']
guess Right' (Known 'J') = [Known '-', Known 'F', Known 'L']
guess Up (Known 'J') = [Known '-', Known 'F', Known '7']
guess Down (Known 'J') = [Known '|', Known 'F', Known '7']
guess Left' (Known '7') = [Known '|', Known 'F', Known 'L']
guess Right' (Known '7') = [Known '-', Known 'F', Known 'L']
guess Up (Known '7') = [Known '|', Known 'J', Known 'L']
guess Down (Known '7') = [Known '-', Known 'L', Known 'J']
guess Left' (Known 'L') = [Known '-', Known 'J', Known '7']
guess Right' (Known 'L') = [Known '|', Known '7', Known 'J']
guess Up (Known 'L') = [Known '-', Known '7', Known 'F']
guess Down (Known 'L') = [Known '|', Known 'F', Known '7']

-- Helpers

allDirections :: [Direction]
allDirections = [Left', Right', Down, Up]

allTiles :: [Tile]
allTiles = [Known '|', Known '-', Known 'J', Known 'L', Known '7', Known 'F']

toGrid :: [String] -> Grid
toGrid input = 
	let 	rows = zip [(x, 0) | x <- [0..]] input
		columns = map (\((r,_), val) -> zip [(r, x) | x <- [0..]] val) rows
	in M.map toTile $ M.fromList $ concat columns

toTile :: Char -> Tile
toTile '.' = Unknown
toTile '#' = Obstruction
toTile char = Known char

tileToChar :: Tile -> Char
tileToChar Unknown = '.'
tileToChar Obstruction = '#'
tileToChar (Known tile) = tile

numberOfRows :: Grid -> Int
numberOfRows = fst . fst . M.findMax

gridRows :: Grid -> [[Tile]]
gridRows grid = map (\row -> map snd $ filter (\x -> (fst $ fst x) == row) $ M.toAscList grid) [0..(numberOfRows grid)]

showGrid :: Grid -> String
showGrid grid = intercalate "\n" $ map (map tileToChar) $ gridRows grid

intersectAll :: Eq a => [[a]] -> [a]
intersectAll [] = []
intersectAll xs = foldl1 intersect xs

converge :: Eq a => (a -> a) -> a -> a
converge = until =<< ((==) =<<)

printGridId :: Grid -> Grid
printGridId grid = traceWith (\v -> '\n' : (showGrid v) ++ "\n") grid

printGrid :: Grid -> IO ()
printGrid grid = do
	putStrLn $ showGrid grid
	
