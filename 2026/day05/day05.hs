import Data.Function ((&))
import Data.Set (Set)
import qualified Data.Set as Set
import Text.Printf

type Screen = [Int]

type Button = Screen -> Screen

emptyScreen :: Screen = [0]

toDecimal = foldl (\acc x -> acc * 10 + x) 0

fromInt :: Int -> Screen
fromInt n = map (read . (: [])) (show n)

-- Operations

append :: Int -> Button
append x [0] = [x]
append x s = s ++ [x]

multiply :: Int -> Button
multiply x = fromInt . (* x) . toDecimal

divide :: Int -> Button
divide x = fromInt . (`div` x) . toDecimal

replace :: Int -> Int -> Button
replace x y = map (\n -> if n == x then y else n)

decimalToOctal :: String -> Int -> String
decimalToOctal [] 0 = "0"
decimalToOctal acc 0 = acc
decimalToOctal acc n = decimalToOctal (show (n `mod` 8) ++ acc) (n `div` 8)

oct :: Button
oct = fromInt . read . decimalToOctal [] . toDecimal

bksp :: Button
bksp [_] = [0]
bksp s = init s

-- End operations

parse :: String -> Button
parse s = case s of
  '*' : n -> multiply (read n)
  '/' : n -> divide (read n)
  n : '-' : '>' : m -> replace (read [n]) (read m)
  "oct" -> oct
  "bksp" -> bksp
  n -> append (read n)

-- Part 1

part1 buttons =
  allCombinations buttons & map execute & unique & sum
  where
    unique [] = []
    unique (h : tl) = h : unique (filter (/= h) tl)

    execute = toDecimal . foldl (&) emptyScreen
    allCombinations list = [[]] ++ combinations 1 ++ combinations 2 ++ combinations 3
      where
        combinations n = mapM (const list) [1 .. n]

-- Part 2

safePress button screen =
  let result = button screen
   in if length result > 4
        then screen
        else result

part2 :: Set Int -> Screen -> [Button] -> Set Int
part2 visited screen buttons =
  if Set.member (toDecimal screen) visited
    then visited
    else foldl (\acc b -> part2 acc (safePress b screen) buttons) (Set.insert (toDecimal screen) visited) buttons

main =
  do
    input <- readFile "input"
    let buttons = lines input & head & words & map (parse . init . tail)
    printf "Part 1: %d\n" (part1 buttons)
    printf "Part 2: %d\n" (Set.foldl' (+) 0 $ part2 Set.empty emptyScreen buttons)
