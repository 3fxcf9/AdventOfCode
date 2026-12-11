import Data.Function ((&))
import Data.List (foldl')
import Data.List.Split (splitOn)
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Sequence as Q
import qualified Data.Set as S
import qualified Data.Vector as V
import Text.Printf

type Group = V.Vector (V.Vector Char)

printGroup :: Group -> IO ()
printGroup = V.mapM_ (putStrLn . concatMap convert . V.toList)
  where
    convert '.' = "  "
    convert '#' = "██"
    convert '@' = "🤖"
    convert 'S' = "🏠"
    convert ch = [ch, ch]

bfs2 :: Group -> [(Int, Int)] -> Int
bfs2 maze start = explore initialQueue initialDistances
  where
    rows = V.length maze
    cols = V.length (V.head maze)

    initialQueue = Q.singleton start
    initialDistances = Map.singleton start 0

    (a, b) <+> (c, d) = (a + c, b + d)

    neighbors :: [(Int, Int)] -> [[(Int, Int)]]
    neighbors pos = map (\offset -> map (add offset) pos) [(0, -1), (0, 1), (-1, 0), (1, 0)] & filter (/= pos)
      where
        add :: (Int, Int) -> (Int, Int) -> (Int, Int)
        add (dr, dc) (r, c) =
          fromMaybe (r, c) $ do
            row <- maze V.!? (r + dr)
            x <- row V.!? (c + dc)
            if x == '#' then Nothing else Just (r + dr, c + dc)

    solved = all (\(r, c) -> maze V.! r V.! c == 'S')

    {-# LANGUAGE BangPatterns #-}
    explore !queue !distances =
      case Q.viewl queue of
        Q.EmptyL -> error "Shelter not found"
        pos Q.:< rest
          | solved pos -> distances Map.! pos
          | otherwise ->
              let (queue', distances') = foldl' (visit pos) (rest, distances) (neighbors pos)
               in explore queue' distances'

    visit pos (queue, distances) npos =
      if Map.notMember npos distances
        then
          let distances' =
                Map.insert npos (distances Map.! pos + 1) distances
           in (queue Q.|> npos, distances')
        else (queue, distances)

findRobots :: Group -> [(Int, Int)]
findRobots group =
  [(r, c) | r <- [0 .. (rows - 1)], c <- [0 .. (cols - 1)]] & filter (\(r, c) -> group V.! r V.! c == '@')
  where
    rows = V.length group
    cols = V.length (V.head group)

main :: IO ()
main =
  do
    groups :: [Group] <- readFile "test" & fmap (map (V.fromList . map V.fromList . lines) . splitOn "\n\n")
    -- mapM_ printGroup groups

    let part1 = groups & foldl (\acc g -> acc * (g & findRobots & map (\r -> bfs2 g [r]) & sum)) 1
    printf "Part 1: %d\n" part1

    -- let g = groups !! 1
    -- let b = bfs2 g (findRobots g)
    -- print b

    let part2 = groups & map (\g -> bfs2 g (findRobots g)) & product
    printf "Part 2: %d\n" part2
