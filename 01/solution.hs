import Data.Map (Map)
import qualified Data.Map as Map

import Data.List ( sortBy )
import Data.Ord ( comparing )

counts :: Ord a => [a] -> Map a Int
counts xs = countHelper xs Map.empty

inc :: (Maybe Int -> Maybe Int)
inc (Just i) = Just $ i + 1
inc Nothing = Just 1

countHelper :: Ord a => [a] -> Map a Int -> Map a Int
countHelper (x : xs) acc = countHelper xs $ Map.alter inc x acc
countHelper [] acc = acc

top3Product :: [(Int, b)] -> Int
top3Product = product . map fst . take 3

countsAsList :: Ord a => [a] -> [(a, Int)]
countsAsList = Map.toList . counts

countsAsSortedList :: Ord a => [a] -> [(a, Int)]
countsAsSortedList = (sortBy (comparing snd)) . countsAsList

parseIntLines :: String -> [Int]
parseIntLines = (map (read::String->Int)) . lines

main :: IO ()
main = do
    s <- readFile "input"
    let ints = parseIntLines s
    let sortedCounts = countsAsSortedList ints
    let prdLeastCommon = top3Product sortedCounts
    let prdMostCommon = top3Product $ reverse sortedCounts
    putStr "Least common: "
    print prdLeastCommon
    putStr "Most common: "
    print prdMostCommon
    return ()
