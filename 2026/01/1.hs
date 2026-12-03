toInt :: String -> Int
toInt str = read str :: Int

type Item = (Int, Int)
type Counter = [Item]

counter :: Counter
counter = []

add :: Counter -> Int -> Counter
add [] id = [(id, 1)]
add ((k, v):resto) id
  | id == k = (id, v + 1) : resto
  | otherwise = (k, v) : add resto id

ev :: Item -> (Counter, Counter) -> Item -> (Counter, Counter)
ev spl (a, b) elem
  | snd elem > snd spl = (elem: a, b)
  | otherwise = (a, elem : b)

split :: Counter -> Item -> (Counter, Counter)
split c spl = foldl (ev spl) ([], []) c

sort :: Counter -> Counter
sort [] = []
sort (piv:resto) = sort a ++ [piv] ++ sort b
  where 
    (a, b) = split resto piv

main :: IO ()
main = do
    input <- getContents
    let ids_str = lines input
    let ids = map toInt ids_str
    
    let counts = foldl add [] ids
    let cSorted = sort counts

    print "Parte 1"
    print (fst (cSorted !! 0) * fst (cSorted !! 1) * fst (cSorted !! 2)) 

    let cSortedR = reverse cSorted
    print "Parte 2"
    print (fst (cSortedR !! 0) * fst (cSortedR !! 1) * fst (cSortedR !! 2))
