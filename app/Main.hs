module Main (main) where

import Data.Foldable (traverse_)
import Exercise
import Exercises.DayFive qualified as DayFive
import Exercises.DayFour qualified as DayFour
import Exercises.DayOne qualified as DayOne
import Exercises.DayThree qualified as DayThree
import Exercises.DayTwo qualified as DayTwo

exercises :: [Exercise]
exercises =
    [ DayOne.answer
    , DayTwo.answer
    , DayThree.answer
    , DayFour.answer
    , DayFive.answer
    ]

main :: IO ()
main =
    traverse_ computeResult exercises
