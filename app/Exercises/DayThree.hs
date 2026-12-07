module Exercises.DayThree where

import Data.Functor (($>))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Matrix (Matrix)
import Data.Matrix qualified as Matrix
import Data.Text (Text)
import Exercise
import Text.Parsec (char, choice, many1, newline, sepBy1)
import Text.Parsec.Text (Parser)

answer :: Exercise
answer =
    Exercise
        { input
        , parser = parser
        , first = id
        , second = const "a"
        }

data Cell
    = Empty
    | Tree
    deriving (Show)

type Input = Matrix Cell

parser :: Parser Input
parser = Matrix.fromLists <$> parseLine `sepBy1` newline

parseLine :: Parser [Cell]
parseLine = many1 parseCell

parseCell :: Parser Cell
parseCell =
    choice
        [ char '#' $> Tree
        , char '.' $> Empty
        ]

input :: Text
input =
    """#...#..
    .......
    ..#...#
    .......
    #...#..
    .......
    ..#...#"""
