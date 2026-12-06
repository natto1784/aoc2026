import Data.List (sortOn)
import Data.Ord (Down (..))
import Text.Parsec (char, choice, many, parse)
import Text.Parsec.String (Parser)

data Color = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Enum, Bounded, Ord, Eq, Show)

numColors :: Int
numColors = fromEnum (maxBound :: Color) + 1

parseColors :: Parser [Color]
parseColors =
  many $
    choice
      [ Red <$ char 'r',
        Orange <$ char 'o',
        Yellow <$ char 'y',
        Green <$ char 'g',
        Blue <$ char 'b',
        Violet <$ char 'v'
      ]

distance :: Color -> Color -> Int
distance x y = ((fromEnum y - fromEnum x - 1) `mod` numColors) + 1

part1 :: [Color] -> Int
part1 colors = sum $ zipWith distance colors (drop 1 colors)

part2 :: [Color] -> Int
part2 = part1 . sortOn (Down . distance Red)

main :: IO ()
main = do
  raw <- readFile "./inputs/day2.in"
  let result = parse parseColors "" raw
  let colors = case result of
        Left err -> error (show err)
        Right xs -> xs

  putStr "Part 1: " >> print (part1 (Red : colors))
  putStr "Part 2: " >> print (part2 (Red : colors))
