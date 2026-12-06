import qualified Data.Set as S

type Coord = (Int, Int)

part1 :: S.Set Coord -> Int -> Int
part1 trees dim =
  length
    [ ()
    | (x, y) <- S.toList trees,
      di <- [1 .. dim - 1 - max x y],
      S.member (x + di, y) trees
        && S.member (x, y + di) trees
        && S.member (x + di, y + di) trees
    ]

part2 :: S.Set Coord -> Int -> Int
part2 trees dim =
  length
    [ ()
    | (x, y) <- S.toList trees,
      dx <- [1 .. dim - 1 - x],
      dy <- [0 .. dim - 1 - y],
      S.member (x + dx, y + dy) trees
        && S.member (x - dy, y + dx) trees
        && S.member (x + dx - dy, y + dy + dx) trees
    ]

main :: IO ()
main = do
  raw <- lines <$> readFile "./inputs/day3.in"
  let dim = length raw
  let trees =
        S.fromList
          [ (x, y)
          | (y, row) <- zip [0 ..] raw,
            (x, val) <- zip [0 ..] row,
            val == '#'
          ]

  print (part1 trees dim)
  print (part2 trees dim)
