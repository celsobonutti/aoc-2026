module Main (main) where

import Data.Foldable (traverse_)
import Exercise
import Exercises.DayOne qualified as DayOne
import Exercises.DayThree qualified as DayThree
import Exercises.DayTwo qualified as DayTwo

exercises :: [Exercise]
exercises =
    [ DayOne.answer
    , DayTwo.answer
    , DayThree.answer
    ]

main :: IO ()
main =
    traverse_ computeResult exercises
