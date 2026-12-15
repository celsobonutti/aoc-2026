module Color (Color (..), parser) where

import Data.Functor (($>))
import Text.Parsec (char, choice)
import Text.Parsec.Text (Parser)

data Color
    = Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet
    deriving (Show, Eq, Ord, Enum)

parser :: Parser Color
parser =
    choice
        [ char 'r' $> Red
        , char 'o' $> Orange
        , char 'y' $> Yellow
        , char 'g' $> Green
        , char 'b' $> Blue
        , char 'v' $> Violet
        ]
