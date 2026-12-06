import Control.Monad (when)
import Data.Function ((&))
import Data.List (elemIndex, findIndex, transpose, (\\))
import Data.List.Split (splitOn)
import qualified Data.Set as Set
import qualified Data.Vector as V
import Text.Printf

type Graph = V.Vector [Int]

parseLine :: String -> (Int, [Int])
parseLine line =
  (read from, splitOn "," toList & map read)
  where
    [from, toList] = splitOn "-" line

-- Part 1 functions

bfs :: Graph -> Set.Set Int -> [Int] -> Int
bfs adj visited [center] = center
bfs adj visited (cur : tl)
  | Set.member cur visited = bfs adj visited tl
  | otherwise = bfs adj (Set.insert cur visited) (tl ++ filter (`Set.notMember` visited) (adj V.! cur))

-- Part 2 functions

nextSlice :: Graph -> [Int] -> [Int] -> [Int]
nextSlice adj prevSlice slice =
  slice & map (head . next)
  where
    next i = (adj V.! i \\ slice) \\ prevSlice

type Matrix = [[Int]]

type Transformation = Matrix -> Matrix

-- - rotating a matrix clockwise means taking its transpose and reversing the order of its columns
-- - rotating a matrix counter-clockwise means taking its transpose and reversing the order of its rows
-- - rotating a matrix by 180° means taking reversing the order of its rows and of its columns
rotations :: [Transformation]
rotations =
  [ id,
    map reverse . transpose, -- clockwise
    reverse . transpose, -- counter-clockwise
    reverse . map reverse, -- 180 deg
    -- Same for its transpose
    transpose,
    map reverse,
    reverse,
    reverse . map reverse . transpose
  ]

findCoordinate value matrix = do
  row <- findIndex (elem value) matrix
  col <- elemIndex value (matrix !! row)
  return (row, col)

testCoordinates matrix = do
  (r1, c1) <- findCoordinate 1 matrix
  (r2, c2) <- findCoordinate 2 matrix
  (r3, c3) <- findCoordinate 3 matrix

  let offsets =
        [ (47 - r1, 30 - c1),
          (29 - r2, 59 - c2),
          (56 - r3, 35 - c3)
        ]
  -- test coordinates
  -- let offsets =
  --       [ (11 - r1, 20 - c1),
  --         (10 - r2, 22 - c2),
  --         (12 - r3, 20 - c3)
  --       ]

  if all (== head offsets) offsets
    then Just (head offsets)
    else Nothing

findCorrectTransformation :: Matrix -> [Transformation] -> (Transformation, (Int, Int))
findCorrectTransformation _ [] = error "Failed"
findCorrectTransformation matrix (f : tl) = case testCoordinates (f matrix) of
  Just offsets -> (f, offsets)
  Nothing -> findCorrectTransformation matrix tl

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

    -- Part 1
    -- Breadth-first search from the sides – the last encountered vertice (furthest from the sides) is the middle
    let sideVertices = V.findIndices (\v -> length v == 3) adj & V.toList
    printf "Part 1: %d\n" (bfs adj Set.empty sideVertices)

    -- Part 2
    -- Strategy: start by finding a side (adjacent three-valued vertices) and scan through the entire grid from it.
    -- Once the grid is found there is 8 possible orientations to test: the four rotations and the four rotations of its transpose.
    -- Recall:
    -- The light with ID 1 goes at coordinates 47,30.
    -- The light with ID 2 goes at coordinates 29,59.
    -- The light with ID 3 goes at coordinates 56,35.
    let aCorner = V.findIndices (\v -> length v == 2) adj & V.head
    let start = adj V.! aCorner & head
    let aSide = aCorner : explore 0 start
        explore prev v
          | null next && not (null last) = v : [head last]
          | otherwise = v : explore v (head next)
          where
            next = adj V.! v & filter (\x -> length (adj V.! x) == 3) & filter (/= prev)
            last = adj V.! v & filter (\x -> length (adj V.! x) == 2)
    let (history, last) = foldl (\(prev : acc, slice) _ -> (slice : prev : acc, nextSlice adj prev slice)) ([[]], aSide) [1 .. (n - 1)]
    let unfold = last : init history

    let (transformation, (dr, dc)) = findCorrectTransformation unfold rotations

    case findCoordinate 2026 (transformation unfold) of
      Just (r, c) -> printf "Part 2: %d,%d\n" (r + dr) (c + dc)
      Nothing -> error "Failed"

    putStrLn "\nCorrectly oriented matrix:"
    printMatrix (transformation unfold)

-- Debug

printMatrix :: (Show a) => [[a]] -> IO ()
printMatrix matrix =
  putStrLn $
    unlines [unwords [replicate (width - length s) ' ' ++ s | s <- row] | row <- strings]
  where
    strings = map (map show) matrix
    width = maximum (map length (concat strings))
