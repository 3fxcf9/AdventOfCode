import Data.Function ((&))
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import Text.Printf

type Board = V.Vector (V.Vector Char)

printBoard :: Board -> IO ()
printBoard = V.mapM_ (putStrLn . V.toList . V.map convert)
  where
    convert '.' = '·'
    convert 'F' = '┌'
    convert '7' = '┐'
    convert 'L' = '└'
    convert 'J' = '┘'
    convert '-' = '─'
    convert '|' = '│'
    convert ch = ch

bb :: Board -> Int -> Int -> Char
bb board r c = fromMaybe '#' ((board V.!? r) >>= (V.!? c))

-- Top, Right, Bottom, Left (as in CSS)
getNeighbors :: Board -> (Int, Int) -> (Char, Char, Char, Char)
getNeighbors board (r, c) = (b (r - 1) c, b r (c + 1), b (r + 1) c, b r (c - 1))
  where
    b = bb board

data Connexion = Damaged | Open | Obstruction deriving (Show)

trySetTrace board (row, col) =
  if bb board row col /= '.'
    then board
    else case (bottom t, left r, top b, right l) of
      (Open, Damaged, Open, Damaged) -> set '|'
      (Open, Obstruction, Open, Obstruction) -> set '|'
      (Open, Obstruction, Damaged, Obstruction) -> set '|'
      (Damaged, Obstruction, Open, Obstruction) -> set '|'
      (Damaged, Obstruction, Damaged, Obstruction) -> set '|'
      (Open, Obstruction, Open, Damaged) -> set '|'
      (Open, Damaged, Open, Obstruction) -> set '|'
      (Damaged, Open, Damaged, Open) -> set '-'
      (Obstruction, Open, Obstruction, Open) -> set '-'
      (Obstruction, Open, Obstruction, Damaged) -> set '-'
      (Obstruction, Damaged, Obstruction, Open) -> set '-'
      (Obstruction, Damaged, Obstruction, Damaged) -> set '-'
      (Obstruction, Open, Damaged, Open) -> set '-'
      (Damaged, Open, Obstruction, Open) -> set '-'
      (Open, Open, Damaged, Damaged) -> set 'L'
      (Open, Open, Obstruction, Obstruction) -> set 'L'
      (Open, Damaged, Obstruction, Obstruction) -> set 'L'
      (Damaged, Open, Obstruction, Obstruction) -> set 'L'
      (Damaged, Damaged, Obstruction, Obstruction) -> set 'L'
      (Open, Open, Obstruction, Damaged) -> set 'L'
      (Open, Open, Damaged, Obstruction) -> set 'L'
      (Damaged, Open, Open, Damaged) -> set 'F'
      (Obstruction, Open, Open, Obstruction) -> set 'F'
      (Obstruction, Open, Damaged, Obstruction) -> set 'F'
      (Obstruction, Damaged, Open, Obstruction) -> set 'F'
      (Obstruction, Damaged, Damaged, Obstruction) -> set 'F'
      (Obstruction, Open, Open, Damaged) -> set 'F'
      (Damaged, Open, Open, Obstruction) -> set 'F'
      (Damaged, Damaged, Open, Open) -> set '7'
      (Obstruction, Obstruction, Open, Open) -> set '7'
      (Obstruction, Obstruction, Open, Damaged) -> set '7'
      (Obstruction, Obstruction, Damaged, Open) -> set '7'
      (Obstruction, Obstruction, Damaged, Damaged) -> set '7'
      (Obstruction, Damaged, Open, Open) -> set '7'
      (Damaged, Obstruction, Open, Open) -> set '7'
      (Open, Damaged, Damaged, Open) -> set 'J'
      (Open, Obstruction, Obstruction, Open) -> set 'J'
      (Open, Obstruction, Obstruction, Damaged) -> set 'J'
      (Damaged, Obstruction, Obstruction, Open) -> set 'J'
      (Damaged, Obstruction, Obstruction, Damaged) -> set 'J'
      (Open, Obstruction, Damaged, Open) -> set 'J'
      (Open, Damaged, Obstruction, Open) -> set 'J'
      _ -> board
  where
    (t, r, b, l) = getNeighbors board (row, col)
    set ch = board V.// [(row, (board V.! row) V.// [(col, ch)])]

    constraint _ '.' = Damaged
    constraint set ch
      | ch `elem` set = Open
      | otherwise = Obstruction -- default because '|' is considered as an obstruction to the cell at its right
    right = constraint "-FL"
    left = constraint "-7J"
    top = constraint "|LJ"
    bottom = constraint "|F7"

solve :: Board -> Board
solve board =
  let board' = [(r, c) | r <- [0 .. rows - 1], c <- [0 .. cols - 1]] & foldl trySetTrace board
   in if board' == board then board else solve board'
  where
    rows = V.length board
    cols = V.length (V.head board)

microseconds '|' = 2
microseconds '-' = 3
microseconds 'F' = 5
microseconds '7' = 7
microseconds 'L' = 11
microseconds 'J' = 13
microseconds _ = 0

boardPrintTime board =
  [(r, c) | r <- [0 .. rows - 1], c <- [0 .. cols - 1]] & foldl (\acc (r, c) -> acc + factor r c * microseconds (bb board r c)) 0
  where
    rows = V.length board
    cols = V.length (V.head board)
    factor r c = 1 + r + 1000 * c

main :: IO ()
main =
  do
    lines <- readFile "input" & fmap lines
    let board = lines & map V.fromList & V.fromList
    printBoard board
    let solved = solve board
    printBoard solved
    printf "Part 1: %d" (boardPrintTime solved)
