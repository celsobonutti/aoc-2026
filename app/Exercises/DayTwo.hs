module Exercises.DayTwo (answer) where

import Data.Functor (($>))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import Exercise
import Text.Parsec (char, choice, many1)
import Text.Parsec.Text (Parser)

answer :: Exercise
answer =
    Exercise
        { input
        , parser
        , first
        , second
        }

type Input = [Color]

data Color
    = Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet
    deriving (Show, Eq, Ord, Enum)

first :: Input -> Int
first = snd . foldl (\(oldColor, accum) newColor -> (newColor, accum + diff oldColor newColor)) (Red, 0)

diff :: Color -> Color -> Int
diff x y
    | diff' > 0 = diff'
    | otherwise = diff' + 6
  where
    diff' = fromEnum y - fromEnum x

count :: Input -> Map Color Int
count =
    Map.fromListWith (+) . fmap (,1)

second :: Input -> Int
second = subtract 5 . Map.foldl (\acc c -> acc + c * 6) 0 . count

parser :: Parser Input
parser = many1 parseColor

parseColor :: Parser Color
parseColor =
    choice
        [ char 'r' $> Red
        , char 'o' $> Orange
        , char 'y' $> Yellow
        , char 'g' $> Green
        , char 'b' $> Blue
        , char 'v' $> Violet
        ]

input :: Text
input = "vvbbyobvroovbrvbyvrbbovobrybvbrvoyorrvbrvroybyoyyvyvrooyoyrobrrrboyvorybybyvbobyoyyvboybbrrobvboyorrovyyobrybovbovrvbvbvvbboyrbvyrbvvoybybvbrobyvvrvovooyyboovybbvyrbovrvyvvbvvvvbrboborvrbbvvbybovoryoboobyvvyvbvryyoooorbovbovorbrbrybrovbrbbyvrbbvbbyvboororrbobbyororryrovbobbovobyroybryvvybbbrybvobyvoyyrrbrvbroovryoybroybvybbbbryvoborbvbboovboovrrvvbbyorbboyvroorobyobyovyrboboyvbvyrvroyyvyvvovrvvvbbvbbbbvbobvvrbroyooryobvoyvyovroyybvyyyoovvborbobyrorrbrryvyyyvovvvyvbbyrrvoybobyrobobbobvyovvryvvbbobrrbrbyybooorbboybbrryvvrbbbovyyvvbboobbrvrvobvyvvvrvbrrvvyobyvvrbboyoobobyvyybvoyoobrbvbrrvrbrvbyyyyvrrbyovovvbobyoobvoyrryrryorvrvvbboboyyvobrvybvovovbryyyoobrvrybbryrrbrorvvrvoorbboyooyrvboyooooyoyrorboybbbbbbyvvrrrovbyybvryoryovvvrbbbbrbrryooryryobvbvvvybbbbrrrrbbooobrbyobybbboyoryrvobryboyvbryorrbryoyrrvoyyvbvoyvbvyoyvrbooorvbryoooorvrobobbbrybyvyovvoyyyvoboybyorrooyyvvvobyoybovvborrvyvvbbyvybryooobyvyobbyrbv"
