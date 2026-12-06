import Control.Monad (when)
import Control.Monad.ST
import Data.Foldable (asum)
import Data.Function ((&))
import Data.List (intersect, (\\))
import Data.List.Split (splitOn)
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV

type Graph = V.Vector [Int]

parseLine :: String -> (Int, [Int])
parseLine line =
  (read from, splitOn "," toList & map read)
  where
    [from, toList] = splitOn "-" line

neighbors _ 0 0 _ = []
neighbors positioned 0 col _ = [positioned V.! (col - 1)]
neighbors positioned row 0 n = [positioned V.! (n * row - 1)]
neighbors positioned row col n = [positioned V.! (n * row + col - 1), positioned V.! (n * (row - 1) + col)]

candidates :: Graph -> Int -> V.Vector Int -> Int -> [Int]
candidates adj n positioned i =
  let row = i `div` n
   in let col = i `mod` n
       in case (row, col) of
            (0, 0) -> adj & V.filter (not . null) & V.map head & V.toList
            (0, c) -> adj V.! (positioned V.! (c - 1))
            (r, 0) -> adj V.! (positioned V.! (i - n)) \\ [positioned V.! (i - n + 1)]
            (1, c) -> adj V.! (positioned V.! (i - n)) \\ [positioned V.! (i - n + 1)]

tryArrange :: Graph -> Int -> V.Vector Int -> Int -> Maybe (V.Vector Int)
tryArrange adj n positioned i
  | i == V.length positioned = Just positioned
  | otherwise =
      asum
        [ tryArrange adj n (positioned V.// [(i, candidate)]) (i + 1)
          | candidate <- candidates adj n positioned i
        ]

main =
  do
    input <- readFile "input"
    let adj' = lines input & map parseLine
    let n = 1 + maximum (concatMap (uncurry (:)) adj')
    let unfolded = adj' >>= \(from, to) -> (from, to) : map (,[from]) to
    let adj = V.accum (++) (V.replicate n []) unfolded -- Some items are empty lists – they will be ignored later

    -- size check
    let nonEmptyCount = V.foldl (\acc cur -> if null cur then acc else 1 + acc) 0 adj
    let n = fromIntegral nonEmptyCount & sqrt & floor
    when (nonEmptyCount /= n * n) $ error "Invalid input"

    -- already positioned vertices
    let positioned = V.replicate nonEmptyCount 0
    -- print (tryArrange adj n positioned 0)

    print adj
    print n
