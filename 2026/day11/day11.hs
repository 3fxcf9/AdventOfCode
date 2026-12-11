import Data.Function ((&))
import Data.List (nub, sortOn)
import Data.Maybe (catMaybes)
import Text.Printf

condition :: Int -> [String] -> Bool
condition acc ("if" : "acc" : "<" : [d]) = acc < read d
condition acc ("if" : "acc" : ">" : [d]) = acc > read d
condition _ _ = True

executeLine :: Int -> [String] -> Int
executeLine acc ("acc" : "=" : "acc" : "+" : d : rest) = if condition acc rest then acc + read d else acc
executeLine acc ("acc" : "=" : d : "-" : "acc" : rest) = if condition acc rest then read d - acc else acc

type Range = (Int, Int)

greaterThan :: Int -> Range -> Maybe Range
greaterThan c (a, b)
  | c <= a = Just (a, b)
  | b < c = Nothing
  | otherwise = Just (c, b)

lesserThan :: Int -> Range -> Maybe Range
lesserThan c (a, b)
  | b <= c = Just (a, b)
  | c < a = Nothing
  | otherwise = Just (a, c)

(.-) :: Range -> Int -> Range
(a, b) .- c = (a - c, b - c)

(-.) :: Int -> Range -> Range
c -. (a, b) = (c - b, c - a)

reverseExecutE :: [String] -> Range -> [Range]
reverseExecutE ("acc" : "=" : "acc" : "+" : [d]) (a, b) = [(a, b) .- read d]
reverseExecutE ("acc" : "=" : "acc" : "+" : d : "if" : "acc" : "<" : [c]) acc = [greaterThan (read c) acc, lesserThan (read c - 1) (acc .- read d)] & catMaybes
reverseExecutE ("acc" : "=" : "acc" : "+" : d : "if" : "acc" : ">" : [c]) acc = [lesserThan (read c) acc, greaterThan (read c + 1) (acc .- read d)] & catMaybes
reverseExecutE ("acc" : "=" : d : "-" : ["acc"]) (a, b) = [read d -. (a, b)]
reverseExecutE ("acc" : "=" : d : "-" : "acc" : "if" : "acc" : "<" : [c]) acc = [greaterThan (read c) acc, lesserThan (read c - 1) (read d -. acc)] & catMaybes
reverseExecutE ("acc" : "=" : d : "-" : "acc" : "if" : "acc" : ">" : [c]) acc = [lesserThan (read c) acc, greaterThan (read c + 1) (read d -. acc)] & catMaybes

mergeRanges :: [Range] -> [Range]
mergeRanges = foldr merge [] . sortOn fst
  where
    merge (a, b) [] = [(a, b)]
    merge (a, b) ((c, d) : rest)
      | b + 1 >= c = (min a c, max b d) : rest
      | otherwise = (a, b) : (c, d) : rest

main :: IO ()
main =
  do
    lines <- readFile "input" & fmap (map words . lines)
    printf "Part 1: %d\n" (foldl executeLine 2026 lines)
    printf "Part 2: %d\n" $ foldl (\acc cur -> concatMap (reverseExecutE cur) acc & mergeRanges) [(2026, 2026)] (reverse lines) & foldl (\acc (a, b) -> acc + b - a + 1) 0
