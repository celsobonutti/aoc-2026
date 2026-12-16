module Exercises.DayFive where

import Control.Monad (replicateM)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Semigroup (stimes)
import Data.Text (Text)
import Data.Text qualified as Text
import Exercise
import Text.Parsec (between, char, choice, digit, sepBy1, space, string, try)
import Text.Parsec.Text (Parser)

answer :: Exercise
answer =
    Exercise
        { input
        , parser
        , first
        , second
        }

second :: Input -> Int
second i = IntSet.foldl (+) 0 $ foldl step (IntSet.singleton 0) $ (stimes (length i) i)
  where
    step :: IntSet -> Action -> IntSet
    step acc action = IntSet.union acc (IntSet.map (applyWithLimit action) acc)

applyWithLimit :: Action -> Int -> Int
applyWithLimit action state = if applied < 10_000 then applied else state
  where
    applied = apply action state

first :: [Action] -> Int
first i = sum $ IntSet.toList $ IntSet.fromList $ foldl (flip apply) 0 <$> generate 3 i

apply :: Action -> Int -> Int
apply (Append x) 0 = x
apply (Append x) y = read $ show y <> show x
apply (Multiply x) y = y * x
apply (Divide x) y = y `div` x
apply (Replace x y) state = replace x y state
apply Oct state = read $ toOctal state
apply Bksp state = bksp state

generate :: Int -> [a] -> [[a]]
generate n x = [1 .. n] >>= flip replicateM x

replace :: Int -> Int -> Int -> Int
replace x y state = read $ Text.unpack $ Text.replace (Text.show x) (Text.show y) $ Text.show state

toOctal :: Int -> String
toOctal 0 = "0"
toOctal x =
    fst $
        foldr step ("", x) (largestPowerOf8 x)
  where
    step _ (acc, 0) = (acc ++ "0", 0)
    step p (acc, r) = (acc ++ show (r `div` p), r `rem` p)

largestPowerOf8 :: Int -> [Int]
largestPowerOf8 x = [n | n <- [0 .. x], isPowerOf8 n]
  where
    isPowerOf8 y
        | y == 1 = True
        | y == 8 = True
        | y < 8 = False
        | otherwise = if y `rem` 8 == 0 then isPowerOf8 (y `div` 8) else False

bksp :: Int -> Int
bksp x
    | x < 10 = 0
    | otherwise = read $ Text.unpack $ Text.init $ Text.show $ x

type Input = [Action]

data Action
    = Append Int
    | Multiply Int
    | Divide Int
    | Replace Int Int
    | Oct
    | Bksp
    deriving (Show, Eq)

parser :: Parser Input
parser =
    parseAction `sepBy1` space

parseAction :: Parser Action
parseAction =
    between (char '[') (char ']') $
        choice
            [ try $ Replace <$> parseNumber <*> ((string "->") *> parseNumber)
            , Append <$> parseNumber
            , Multiply <$> (char '*' *> parseNumber)
            , Divide <$> (char '/' *> parseNumber)
            , Oct <$ string "oct"
            , Bksp <$ string "bksp"
            ]

parseNumber :: Parser Int
parseNumber = do
    read . pure <$> digit

input :: Text
input = "[*5] [oct] [7] [0->9] [bksp] [8] [1->9] [/3] [*6]"
