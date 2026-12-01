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

top3Product = product . map fst . take 3

main :: IO ()
main = do
    s <- readFile "input"
    let ints = map (read::String->Int) $ lines s
    let cnts = counts ints
    let asList = Map.toList cnts
    let srt = sortBy (comparing snd) asList
    let prdLeastCommon = top3Product srt
    let prdMostCommon = top3Product $ reverse srt
    putStr "Least common: "
    putStrLn $ show prdLeastCommon
    putStr "Most common: "
    putStrLn $ show prdMostCommon
    return ()
