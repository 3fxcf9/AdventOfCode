import Basement.Block (cons)
import Data.Function ((&))
import Data.List (elemIndex, findIndex, intercalate, nub, sort, union)
import Data.List.Split (splitOn)
import qualified Data.Map as Map
import Data.Maybe (fromJust, fromMaybe)
import qualified Data.Vector as V
import Text.Printf

data Constraint
  = At (Int, Int)
  | From String (Int, Int)
  | Between String String
  deriving (Show)

parseLine :: String -> (String, Constraint)
parseLine line =
  case (at, from, between) of
    ([_, x], [_], [_]) -> (name, At (readPair x))
    ([_], [x, y], [_]) -> (name, From y (readPair x))
    ([_], [_], [_, x]) -> case splitOn " and " x of
      [a, b] -> (name, Between a b)
      _ -> error "Invalid input"
    _ -> error "Invalid input"
  where
    [name, rest] = splitOn " is " line
    from = splitOn " from " rest
    between = splitOn "between " rest
    at = splitOn "at " rest

    readOffset ('+' : xs) = read xs
    readOffset xs = read xs

    readPair s = case splitOn "," s of
      [a, b] -> (readOffset a, readOffset b)
      _ -> error "Invalid input"

type Found = [(String, (Int, Int))]

solve :: [(String, Constraint)] -> Found -> String -> ((Int, Int), Found)
solve points found current = case lookup current found of
  Just coordinates -> (coordinates, (current, coordinates) : found)
  Nothing -> case fromJust (lookup current points) of
    At coordinates -> (coordinates, (current, coordinates) : found)
    From p (dx, dy) ->
      let ((x, y), found') = solve points found p
          coordinates = (x + dx, y + dy)
       in (coordinates, (current, coordinates) : found')
    Between a b ->
      let ((xa, ya), founda) = solve points found a
          ((xb, yb), foundb) = solve points founda b
          coordinates = ((xa + xb) `div` 2, (ya + yb) `div` 2)
       in (coordinates, (current, coordinates) : foundb)

extractName (At _) = []
extractName (From p _) = [p]
extractName (Between a b) = [a, b]

buildXMatrix :: [String] -> [(String, Constraint)] -> [[Int]]
buildXMatrix names [] = []
buildXMatrix names ((name, At (x, _)) : rest) = ([if name == n then 1 else 0 | n <- names] ++ [x]) : buildXMatrix names rest
buildXMatrix names ((name, From point (dx, _)) : rest) = ([if name == n then 1 else (if n == point then -1 else 0) | n <- names] ++ [dx]) : buildXMatrix names rest
buildXMatrix names ((name, Between a b) : rest) = ([if name == n then 2 else (if n == a || n == b then -1 else 0) | n <- names] ++ [0]) : buildXMatrix names rest

buildYMatrix :: [String] -> [(String, Constraint)] -> [[Int]]
buildYMatrix names [] = []
buildYMatrix names ((name, At (_, y)) : rest) = ([if name == n then 1 else 0 | n <- names] ++ [y]) : buildYMatrix names rest
buildYMatrix names ((name, From point (_, dy)) : rest) = ([if name == n then 1 else (if n == point then -1 else 0) | n <- names] ++ [dy]) : buildYMatrix names rest
buildYMatrix names ((name, Between a b) : rest) = ([if name == n then 2 else (if n == a || n == b then -1 else 0) | n <- names] ++ [0]) : buildYMatrix names rest

hasX (name, _) | name == "X" = True
hasX (_, From p _) | p == "X" = True
hasX (_, Between a b) | a == "X" || b == "X" = True
hasX _ = False

main :: IO ()
main =
  do
    constraints <- readFile "input" & fmap (map parseLine . lines)
    let ((x, y), found) = solve constraints [] "SHOVEL"
    printf "Part 1: %d,%d\n" x y

    {- Part 2: create an augmented matrix to represent the system of linear equations given by the input. The three types of equations are
      x1     = A
      x2     = x1 + B
      2 * x3 = x1 + x2
      or, in matrix form
      |  1  0  0 |   | x1 |   | A |    <- 1 to self                          ; A at the end
      | -1  1  0 | x | x2 | = | B |    <- +1 to self and -1 to the other     ; B at the end
      | -1 -1  2 |   | x3 |   | 0 |    <- +2 to self and -1 to the two others; 0 at the end
      Since we only want to solve for X, it is sufficient to put the column representing X at the end and to use Gauss elimination. For that purpose I use an augmented matrix :
      |  1  0  0 . A |
      | -1  1  0 . B |
      | -1 -1  2 . 0 |
    -}
    let names = map fst constraints `union` concatMap (extractName . snd) constraints & nub & sort
    let namesXlast = filter (/= "X") names ++ ["X"]

    let xmatrix = buildXMatrix namesXlast constraints
    let ymatrix = buildYMatrix namesXlast constraints

    writeFile "xmatrix.csv" $
      unlines (map (intercalate "," . map show) xmatrix)
    writeFile "ymatrix.csv" $
      unlines (map (intercalate "," . map show) ymatrix)

    printf "For part 2, execute `python3 rref.py`\n"

-- Plot the points
-- let names = map fst constraints
-- let locations = foldl (\acc cur -> snd (fromMaybe ((0, 0), acc) (solve2 constraints acc cur))) [] names & map snd
--
-- let (xmin, xmax) = (map fst locations & minimum, map fst locations & maximum)
-- let (ymin, ymax) = (map snd locations & minimum, map snd locations & maximum)
--
-- writeFile "data.dat" $ unlines [show x ++ " " ++ show y | (x, y) <- locations]
--
-- writeFile "plot.gp" $
--   unlines
--     [ "set terminal qt",
--       "set mouse",
--       "set grid",
--       "plot 'data.dat' using 1:2 with points title 'Data'"
--     ]

-- solve2 :: [(String, Constraint)] -> Found -> String -> Maybe ((Int, Int), Found)
-- solve2 points found current = case lookup current found of
--   Just coordinates -> Just (coordinates, (current, coordinates) : found)
--   Nothing -> do
--     instr <- lookup current points
--     case instr of
--       At coordinates -> Just (coordinates, (current, coordinates) : found)
--       From p (dx, dy) -> do
--         ((x, y), found') <- solve2 points found p
--         let coordinates = (x + dx, y + dy)
--         Just (coordinates, (current, coordinates) : found')
--       Between a b -> do
--         ((xa, ya), founda) <- solve2 points found a
--         ((xb, yb), foundb) <- solve2 points founda b
--         let coordinates = ((xa + xb) `div` 2, (ya + yb) `div` 2)
--         Just (coordinates, (current, coordinates) : foundb)
--
-- toMatrix locations =
--   "<pre><code>" ++ concatMap line [ymin .. ymax] ++ "</code></pre>"
--   where
--     line i = concatMap (cell i) [xmin .. xmax] ++ "\n"
--     cell i j = if (j, i) `elem` locations then "@" else " "
--     (xmin, xmax) = (map fst locations & minimum, map fst locations & maximum)
--     (ymin, ymax) = (map snd locations & minimum, map snd locations & maximum)
