import Debug.Trace (traceShow)
type Mapi = [(Char,Int)]
type Bucks = [(Int, [Char])]

getMap :: String -> Mapi
getMap str = foldr (\(i, e) acc -> if e == '?' then acc else (e, i) : acc) [] $ zip [0..] str

cross :: Int -> (Char, Int) -> Bucks -> Bucks
cross n (c, i) [] = [(i `mod` n, [c])]
cross n (c,i) (x:xs)
    | i `mod` n == fst x = (fst x, c : snd x): xs
    | otherwise = x : cross n (c,i) xs 

check :: Mapi -> Int -> Bool
check mapi n = all (\(_, str) -> unique str) list
    where 
        list = foldr (\(k, l) acc -> cross n (k,l) acc) [] mapi
        unique str = length str == 0 || all (\e -> e == (head str)) str

solve :: Mapi -> Int -> Int
solve mapi n = if check mapi n 
    then n
    else 
        solve mapi (n+1)


main :: IO ()
main = do
    content <- getContents
    let pat = foldr (\ e acc -> e ++ acc) [] (lines content)
    let mapi = getMap pat

    print $ "Part 2 answer: " ++ (show $ solve mapi 1)
