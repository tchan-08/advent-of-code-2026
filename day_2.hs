main :: IO ()

getPositionOfChar :: Char -> [Char] -> Int
getPositionOfChar _ [] = 1
getPositionOfChar chr (c:cr) = if chr == c then 1 else 1 + getPositionOfChar chr cr
-- we need to get the position of a character in a pattern for the modular arithmetic

-- >>> getPositionOfChar 'g' "roygbv"
-- 4

iterateThrough :: Char -> [Char] -> [Char] -> Int
iterateThrough _ [] _ = 0
iterateThrough _ _ [] = 0
iterateThrough c pattern (y:ys)
  | c /= y = ((getPositionOfChar y pattern  - getPositionOfChar c pattern) `mod` length pattern) + iterateThrough y pattern ys
  | otherwise = length pattern + iterateThrough c pattern ys
-- instead of iterating through an infinite list, we can just do some modular arithmetic to get the distance travelled

-- >>> iterateThrough 'r' "roygbv" "oy"
-- 2

solution = do
  let pattern = "roygbv"
  program <- readFile "day_2_input.txt"
  pure $ iterateThrough (head pattern) pattern program

-- >>> solution
-- 3270

main = do print "hi"
