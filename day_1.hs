import Data.List(sortOn, sort, group)

main :: IO ()

groupThatThang :: [Int] -> [[Int]]
groupThatThang = reverse . sortOn length . group . sort
-- first, we sort so that all duplicates are contiguous
-- then, we group duplicates (now contiguous) together
-- then, we sort the list by the lengths of each group
-- finally, we reverse


-- >>> groupThatThang [4,4,3,2,1,5]
-- [[4,4],[5],[1],[2],[3]]

extractThatThang :: [[Int]] -> [Int]
extractThatThang [] = []
extractThatThang (x:xs) = case x of
  [a] ->  a : extractThatThang xs
  (a:as) -> a : extractThatThang xs
-- recurse through a list of groups, and extract only the first instance in a group

-- >>> extractThatThang [[4,4],[5],[1],[2],[3]]
-- [4,5,1,2,3]

solution = do
  contents <- readFile "day_1_input.txt"
  let numbersSTR = lines contents
  let numbers = map read numbersSTR
  pure $ foldr (*) 1 (take 3 $ extractThatThang $ groupThatThang numbers)
-- first, read the file
-- then, map the read function to each string, turning them into integer
-- then, group, extract, take the first 3 (most common), then fold by multiplying

-- >>> solution
-- 208811148

main = do print "hi"
