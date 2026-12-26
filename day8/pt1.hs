
main :: IO ()
main = do
	putStr "Seed: "
	seed <- getLine
	putStr "Password start: "
	start <- getLine
	putStr "Password length: "
	len <- getLine
	print $ getPassword seed (read start) (read len)

getPassword :: String -> Int -> Int -> String
getPassword seed start len = 
	take len $ drop (start - 1) $ foldl f seed [1..(guessStepNumber (start + len - (length seed)))]
	where f acc x = acc ++ stepPass x acc

stepPass :: Int -> String -> String
stepPass n = reverse . take n . drop (n - 1)

guessStepNumber :: Int -> Int
guessStepNumber base = (+) 1 $ ((floor $ sqrt $ fromIntegral $ (+) 1 $ 8 * base) - 1 ) `div` 2
