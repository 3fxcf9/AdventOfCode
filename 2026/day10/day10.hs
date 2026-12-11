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

computeShelterDistances :: Group -> Map (Int, Int) Int
computeShelterDistances maze = explore 0 shelters (Map.fromSet (const 0) shelters)
  where
    shelters = S.fromList [(r, c) | (r, row) <- zip [0 ..] (V.toList maze), (c, 'S') <- zip [0 ..] (V.toList row)]

    explore d queue dists
      | S.null queue = dists
      | otherwise = explore (d + 1) next (Map.union dists (Map.fromSet (const (d + 1)) next))
      where
        next = S.fromList [n | q <- S.toList queue, n <- neighbors q, Map.notMember n dists]

    neighbors (r, c) = [(r - 1, c), (r + 1, c), (r, c - 1), (r, c + 1)] & filter valid
    valid (r, c) = fromMaybe False $ do
      row <- maze V.!? r
      x <- row V.!? c
      return (x /= '#')

astar :: Group -> [(Int, Int)] -> Int
astar maze start = explore initialQueue initialDistances
  where
    -- Actual distance of the farthest robot to its shelter
    heuristic pos = maximum (0 : map (\p -> computeShelterDistances maze & Map.findWithDefault maxBound p) pos)

    initialQueue = let h = heuristic start in S.singleton (h, h, start) -- (f_score, heuristic, position); order matters for minView
    initialDistances = Map.singleton start 0

    solved = all (\(r, c) -> maze V.! r V.! c == 'S')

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

    explore queue distances =
      case S.minView queue of
        Nothing -> error "Shelter not found"
        Just ((_, _, pos), rest)
          | solved pos -> distances Map.! pos
          | otherwise ->
              let (queue', distances') = foldl' (visit pos) (rest, distances) (neighbors pos)
               in explore queue' distances'

    visit pos (queue, distances) npos
      | maybe False (<= g) oldDistance = (queue, distances) -- no better path
      | otherwise = (S.insert (g + h, h, npos) withoutCurrent, Map.insert npos g distances)
      where
        g = distances Map.! pos + 1
        h = heuristic npos
        oldDistance = Map.lookup npos distances
        withoutCurrent = maybe queue (\o -> S.delete (o + h, h, npos) queue) oldDistance

findRobots :: Group -> [(Int, Int)]
findRobots group =
  [(r, c) | r <- [0 .. (rows - 1)], c <- [0 .. (cols - 1)], group V.! r V.! c /= '@']
  where
    rows = V.length group
    cols = V.length (V.head group)

main :: IO ()
main =
  do
    groups :: [Group] <- readFile "input" & fmap (map (V.fromList . map V.fromList . lines) . splitOn "\n\n")
    mapM_ printGroup groups

    let part1 = groups & foldl (\acc g -> acc * (g & findRobots & map (\r -> astar g [r]) & sum)) 1
    printf "Part 1: %d\n" part1

    let part2 = groups & map (\g -> astar g (findRobots g)) & product
    printf "Part 2: %d\n" part2
