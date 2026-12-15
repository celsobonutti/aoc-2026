module Exercises.DayTwo (answer) where

import Color (Color (..))
import Color qualified as Color
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import Exercise
import Text.Parsec (many1)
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
parser = many1 Color.parser

input :: Text
input = "vvbbyobvroovbrvbyvrbbovobrybvbrvoyorrvbrvroybyoyyvyvrooyoyrobrrrboyvorybybyvbobyoyyvboybbrrobvboyorrovyyobrybovbovrvbvbvvbboyrbvyrbvvoybybvbrobyvvrvovooyyboovybbvyrbovrvyvvbvvvvbrboborvrbbvvbybovoryoboobyvvyvbvryyoooorbovbovorbrbrybrovbrbbyvrbbvbbyvboororrbobbyororryrovbobbovobyroybryvvybbbrybvobyvoyyrrbrvbroovryoybroybvybbbbryvoborbvbboovboovrrvvbbyorbboyvroorobyobyovyrboboyvbvyrvroyyvyvvovrvvvbbvbbbbvbobvvrbroyooryobvoyvyovroyybvyyyoovvborbobyrorrbrryvyyyvovvvyvbbyrrvoybobyrobobbobvyovvryvvbbobrrbrbyybooorbboybbrryvvrbbbovyyvvbboobbrvrvobvyvvvrvbrrvvyobyvvrbboyoobobyvyybvoyoobrbvbrrvrbrvbyyyyvrrbyovovvbobyoobvoyrryrryorvrvvbboboyyvobrvybvovovbryyyoobrvrybbryrrbrorvvrvoorbboyooyrvboyooooyoyrorboybbbbbbyvvrrrovbyybvryoryovvvrbbbbrbrryooryryobvbvvvybbbbrrrrbbooobrbyobybbboyoryrvobryboyvbryorrbryoyrrvoyyvbvoyvbvyoyvrbooorvbryoooorvrobobbbrybyvyovvoyyyvoboybyorrooyyvvvobyoybovvborrvyvvbbyvybryooobyvyobbyrbv"
