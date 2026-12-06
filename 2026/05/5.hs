maxMod :: Int
maxMod = 10000

data Key = Octal
    | Bksp
    | Mult Int
    | Div Int
    | Switch Int Int
    | Append Int
    deriving(Show, Eq)

parseKey :: String -> Key
parseKey "oct" = Octal
parseKey "bksp" = Bksp
parseKey ('*':xs) = Mult $ read xs
parseKey ('/':xs) = Div $ read xs
parseKey (a:'-':'>':b) = Switch (read [a]) (read b)
parseKey s = Append $ read s


getKeys :: String -> [Key]
getKeys s = map (parseKey . tail . init) $ words s


toOctal :: Int -> Int
toOctal 0 = 0
toOctal n = (toOctal $ div n 8) * 10 + (n `mod` 8)  

switch :: Int -> Int -> Int -> Int
switch 0 _ _ = 0
switch n a b = if digit == a
    then (switch initti a b)*10 + b
    else (switch initti a b)*10 + digit
    where 
        digit = n `mod` 10
        initti = div n 10

applyKey :: Key -> Int -> Int
applyKey Octal n = toOctal n
applyKey Bksp n = n `div` 10
applyKey (Mult a) n = n * a
applyKey (Div a) n = n `div` a
applyKey (Switch a b) n = switch n a b
applyKey (Append a) n = n*10 + a


solve :: [Key] -> [Int]
solve keys = go [] [0]
    where 
        go visited [] = visited
        go visited (u:stack) 
            | u `elem` visited = go visited stack
            | otherwise = go (u:visited) (neighbours u ++ stack)

        neighbours u = [v | k <-keys, let v = applyKey k u, v < maxMod]


main :: IO ()
main = do
    input <- getContents
    print $ (sum . solve . getKeys) input
    