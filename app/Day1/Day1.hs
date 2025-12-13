module Day1.Day1 where
import Prelude hiding (Left, Right)

solve :: FilePath -> IO ()
solve file = do
  input <- readFile file
  let moves = map parseMove $ lines input
  print $ solve1 moves
  print $ solve2 moves

type Position = Integer
type Direction = Integer
type Shift = Integer
data Move = Move Direction Shift

left = -1 :: Direction
right = 1 :: Direction

parseMove :: String -> Move
parseMove s = case head s of
  'L' -> Move left shift
  'R' -> Move right shift
  where
    shift = read $ tail s :: Shift

move :: Move -> Position -> Position
move (Move dir s) start = (start+s*dir) `mod` 100

-- Count the number of times the position is 0
solve1 :: [Move] -> Integer
solve1 moves = solve1' moves 50 0
  where
    solve1' [] _ z = z
    solve1' (m : ms) start z =
      let end = move m start
       in solve1' ms end (if end == 0 then z + 1 else z)

moveZeroes :: Move -> Position -> (Position, Integer)
moveZeroes m@(Move dir shift) start
  -- Ending at 0 after turning left
  | start > 0 && end == 0 = (move m start, 1)
  -- Ending 'below' 0 after turning left, starting from a nonzero position.
  -- then for sure we passed over 0 once.
  | start > 0 && end < 0 = (move m start, (abs end `div` 100) + 1)
  | otherwise = (move m start, abs end `div` 100)
    where end = start+shift*dir


-- Count the number of times the position becomes 0 even during a move 
solve2 :: [Move] -> Integer
solve2 moves = solve2' moves 50 0
  where
    solve2' [] _ z = z
    solve2' (m:ms) start z =
      let (end, zeroes) = moveZeroes m start
      in solve2' ms end (z+zeroes)