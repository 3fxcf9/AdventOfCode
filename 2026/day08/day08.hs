import Data.Function ((&))
import Data.List.Split (splitOn)
import Text.Printf

parse :: [String] -> (String, Int, Int)
parse [line1, line2, line3] = (value line1, value line2 & read, value line3 & read)
  where
    value = tail . tail . dropWhile (/= ':')

prevIndex :: Int -> Int -> Int
prevIndex s_0 x =
  let prev_x = 2 * i - k
   in if prev_x < s_0 then prev_x else prevIndex s_0 prev_x
  where
    delta = 1 + 8 * (x - s_0) & fromIntegral
    i = (sqrt delta - 1) / 2 & floor
    k = x - s i
    s i = s_0 + i * (i + 1) `div` 2

solve seed from len = [prevIndex (length seed) x | x <- [from - 1 .. (from - 1 + len - 1)]] & map (seed !!)

main :: IO ()
main =
  do
    lines <- readFile "input" & fmap lines
    let (seed, from, len) = parse lines

    {- Let’s find a recursion formula to find the index of any character in the seed. First, let’s split the generated string into slices, each one character longer than the previous one, and denote by k the index of a char within its slice

        seed: abcde
            abcde | a | cb | edc | caed | ebcae | cd ...
        i = 0       1   2    3     4      5       6  ...
        k = 01234   0   01   012   0123   01234   01 ...

      We know that the j-th slice is a reverse copy of the –zero-indexed and bounds included– slice (j-1)..2*(j-1) from which we deduce the "previous" position of the character at index x in the final expanded string:

        prev_x = 2*(j-1) - k

      If prev_x is less than 5 we know it, otherwise we repeat the procedure. What remains is an efficient way to find j and k. What follows aim to find i = j-1 (the index of the slice preceding the one containing x).
      The i-th expansion step adding i chars to the string, the length of the string after this step will be s_i = s_0 + i(i+1)/2 where s_0 is the seed length. The (global) zero-based index of the first character in the i-th slice is also s_i. We then need the greatest i such that s_i <= x, and k will follow by k = x-s_i. Solving

        s_i <= x  iff  i(i+1) <= 2(x - s_0)

      for i yields

        i <= imax = floor((sqrt(Δ) - 1)/2)   with   Δ = 1 + 4 * (2(x-s_0)) = 1 + 8(x-s_0)

      Finally (remembering that i = j-1), all we need is

        i = floor((sqrt(Δ) - 1)/2)   where   Δ = 1 + 4 * (2(x-s_0)) = 1 + 8(x-s_0)
        k = x - s_i
        prev_x = 2(j-1) - k = 2i - k
    -}

    printf "Part 1: %s\n" $ solve seed from len
    printf "Part 2: %s\n" $ solve seed (10 ^ 14 + from) len
