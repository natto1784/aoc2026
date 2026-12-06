import Data.List (sort, sortOn)
import qualified Data.List.NonEmpty as NE
import Data.Ord (Down(..))

solve :: Ord a => (Int -> a) -> [Int] -> Int
solve order =
    product
    . take 3
    . map NE.head
    . sortOn (order . length)
    . NE.group
    . sort

main :: IO ()
main =
  do
    raw <- readFile "./inputs/day1.in"
    let containers = map read $ lines raw
    putStr "Part 1: " >> print (solve Down containers)
    putStr "Part 2: " >> print (solve id containers)
