getProgram :: String -> String
getProgram x = case lines x of
  [] -> ""
  p : _ -> p

-- pattern is an infinite string
pattern :: String
pattern = cycle "roygbv"

indexFrom1Of :: Char -> String -> Int
indexFrom1Of = indexOfAcc 1

indexOfAcc :: Int -> Char -> String -> Int
indexOfAcc _ _ [] = error "char not in string"
indexOfAcc acc a (x : xs) =
  if a == x
    then acc
    else indexOfAcc (acc + 1) a xs

distFromTo :: Char -> Char -> String -> Int
distFromTo _ _ [] = 0
distFromTo a b (x : xs) =
  if a == x
    then indexFrom1Of b xs
    else distFromTo a b xs

dist :: Char -> Char -> Int
dist a b = distFromTo a b pattern

processProgram :: String -> (Char -> String -> (Char, String)) -> Int
processProgram = processProgramAcc 0 'r'

processProgramAcc :: Int -> Char -> String -> (Char -> String -> (Char, String)) -> Int
processProgramAcc acc _ [] _ = acc
processProgramAcc acc curr instr f =
  let (next, others) = f curr instr
   in processProgramAcc (acc + (dist curr next)) next others f

extractFirst :: Char -> String -> (Char, String)
extractFirst _ (x : xs) = (x, xs)
extractFirst _ [] = error "empty list"

extractLargestDistanceInstruction :: Char -> String -> (Char, String)
extractLargestDistanceInstruction curr (x : xs) = extractLargestDistanceInstructionAcc x curr [] xs
extractLargestDistanceInstruction _ [] = error "empty list"

extractLargestDistanceInstructionAcc :: Char -> Char -> String -> String -> (Char, String)
extractLargestDistanceInstructionAcc winnerAcc _ skipped [] = (winnerAcc, skipped)
extractLargestDistanceInstructionAcc winnerAcc curr skipped (x : xs) =
  let distToWinner = dist curr winnerAcc
   in if distToWinner == 6
        -- found furthest candidate, break the search
        then (winnerAcc, skipped ++ (x : xs))
        -- continue searching
        else
          if dist curr x > distToWinner
            -- new winner
            then extractLargestDistanceInstructionAcc x curr (winnerAcc : skipped) xs
            -- same winner
            else extractLargestDistanceInstructionAcc winnerAcc curr (x : skipped) xs

main :: IO ()
main = do
  s <- readFile "02/input"
  let program = getProgram s
  putStr "Program: "
  putStrLn program
  putStr "Solution 1: "
  print $ processProgram program extractFirst
  putStr "Solution 2: "
  print $ processProgram program extractLargestDistanceInstruction
  return ()
