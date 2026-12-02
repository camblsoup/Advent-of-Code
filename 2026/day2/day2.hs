import Data.List (elemIndex, sortBy)

main :: IO ()
main = do
    contents <- readFile "input.txt"
    let program = head (lines contents)
        traverse_length = traverseString program 'r' 0
        reordered_traverse_length = traverseString (colorSort program) 'r' 0
    putStrLn ("Part 1: " ++ show traverse_length)
    putStrLn ("Part 2: " ++ show reordered_traverse_length)

getNextWaypoint :: Char -> Char
getNextWaypoint 'r' = 'o'
getNextWaypoint 'o' = 'y'
getNextWaypoint 'y' = 'g'
getNextWaypoint 'g' = 'b'
getNextWaypoint 'b' = 'v'
getNextWaypoint 'v' = 'r'

traverseString :: String -> Char -> Int -> Int
traverseString [] _ acc = acc
traverseString (x:xs) c acc
    | getNextWaypoint c == x = traverseString xs x (acc + 1)
    | otherwise              = traverseString (x:xs) (getNextWaypoint c) (acc + 1)

colorSort :: String -> String
colorSort = sortBy (\x y -> if (elemIndex x colorArr) <= (elemIndex y colorArr) then LT else GT)
            where colorArr = ['r', 'v', 'b', 'g', 'y', 'o']
