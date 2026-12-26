main :: IO ()
main = do
	putStr "Seed: "
	seed <- getLine
	putStr "Password start: "
	start <- getLine
	putStr "Password length: "
	len <- getLine
	print $ getPassword seed (100000000000000 + (read start)) (read len)

getPassword :: String -> Int -> Int -> String
getPassword seed start len = 
	map (getPassChar seed) [(start)..(start + len - 1)]

getPassChar :: String -> Int -> Char
getPassChar seed num
	| num <= (length seed) = seed !! (num - 1)
	| otherwise = getPassChar seed $ reference seed num

reference :: String -> Int -> Int
reference seed num =
	let step = stepN (num - (length seed))
	in (step * 2) - 1 - (num - (firstInStep seed step))

firstInStep :: String -> Int -> Int
firstInStep seed step = (length seed) + (step * (step - 1) `div` 2) + 1

stepN :: Int -> Int
stepN base = (ceiling $ sqrt $ fromIntegral $ 8 * base + 1) `div` 2
