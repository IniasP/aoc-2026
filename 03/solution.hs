type Coord = (Int, Int)

type Vec = (Int, Int)

parseAsCoords :: String -> [Coord]
parseAsCoords s =
  [ (x, y)
  | (line, y) <- zip (lines s) [0 ..],
    (char, x) <- zip line [0 ..],
    char == '#'
  ]

isSameYCandidate :: Coord -> Coord -> Bool
isSameYCandidate (x1, y1) (x2, y2) = x2 >= x1 && y2 == y1

isAnyCandidate :: Coord -> Coord -> Bool
isAnyCandidate (x1, y1) (x2, y2) = x2 >= x1 && y2 >= y1

or' :: (a -> Bool) -> (a -> Bool) -> (a -> Bool)
or' p1 p2 x = (p1 x) || (p2 x)

canCompleteSquare :: Coord -> Coord -> [Coord] -> Bool
canCompleteSquare c1 c2 rest =
  let c3 = nextSquarePoint c1 c2
      c4 = nextSquarePoint c2 c3
   in length (filter (or' (== c3) (== c4)) rest) == 2

vectorFromTo :: Coord -> Coord -> Vec
vectorFromTo (x1, y1) (x2, y2) = (x2 - x1, y2 - y1)

rotate90DegreesClockWise :: Vec -> Vec
rotate90DegreesClockWise (x, y) = (-y, x)

csum :: Coord -> Coord -> Coord
csum (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

applyVec :: Coord -> Vec -> Coord
applyVec = csum

nextSquarePoint :: Coord -> Coord -> Coord
nextSquarePoint c1 c2 = applyVec c2 (rotate90DegreesClockWise $ vectorFromTo c1 c2)

countSquaresFrom :: (Coord -> Coord -> Bool) -> Coord -> [Coord] -> Int
countSquaresFrom selector c cs =
  let candidates = filter (selector c) cs
   in sum (map (\c2 -> if canCompleteSquare c c2 cs then 1 else 0) candidates)

countSquares :: (Coord -> Coord -> Bool) -> [Coord] -> Int
countSquares f (c : cs) = (countSquaresFrom f c cs) + countSquares f cs
countSquares _ [] = 0

countStraightSquares :: [Coord] -> Int
countStraightSquares = countSquares isSameYCandidate

countRotatedSquares :: [Coord] -> Int
countRotatedSquares = countSquares isAnyCandidate

main :: IO ()
main = do
  s <- readFile "03/input"
  let cs = parseAsCoords s
  putStr "Part 1: "
  print $ countStraightSquares cs
  putStr "Part 2: "
  print $ countRotatedSquares cs
  return ()
