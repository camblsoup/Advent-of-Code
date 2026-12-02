import Data.List (foldl', sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M

main = do
    contents <- readFile "input.txt"
    let file_lines = lines contents
        counts = foldl' (\acc x -> M.insertWith (+) x 1 acc) M.empty file_lines
        top_three = take 3 (sortCountsDesc counts)
        bottom_three = take 3 (sortCountsAsc counts)
        prod_top_three = foldr (*) 1 (map (\(x, _) -> read x :: Int) top_three)
        prod_bottom_three = foldr (*) 1 (map (\(x, _) -> read x :: Int) bottom_three)
    putStrLn ("Part 1: " ++ show prod_top_three)
    putStrLn ("Part 2: " ++ show prod_bottom_three)

sortCountsAsc :: Map String Int -> [(String, Int)]
sortCountsAsc m = (sortOn snd (M.toList m))

sortCountsDesc :: Map String Int -> [(String, Int)]
sortCountsDesc m = reverse (sortCountsAsc m)
