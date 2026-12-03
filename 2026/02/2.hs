counter :: String -> [(Char, Int)]
counter str = foldr (\e acc -> newAcc e acc) [] str
    where
        newAcc e [] = [(e, 1)]
        newAcc e ((k,v):xs) 
            | e == k = (k, v+1) : xs
            | otherwise = (k,v) : newAcc e xs


getCount :: [(Char, Int)] -> Char -> Int
getCount [] x = 0
getCount ((k,v): conts) x
    | k == x = v 
    | otherwise = getCount conts x


solve :: String -> [(Char, Int)] -> Int
solve "" _ = 0
solve (x:xs) cont
    | contx == 0 = (solve xs cont) - 1
    | otherwise =  5 + 6*(contx - 1) + max (solve xs cont) 0

    where 
        contx = getCount cont x        



main :: IO ()
main = do
    line <- getContents
    let cont = counter line

    putStrLn $ "Part 2 answer: " ++ show (solve "rvbgyo" cont + 1)