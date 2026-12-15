{-# LANGUAGE GADTs #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE NoFieldSelectors #-}

module Exercise where

import Data.Text (Text)
import Text.Parsec (parse)
import Text.Parsec.Text (Parser)

data Exercise where
    Exercise ::
        forall a b c.
        (Show b, Show c) =>
        { input :: Text
        , parser :: Parser a
        , first :: a -> b
        , second :: a -> c
        } ->
        Exercise

computeResult :: Exercise -> IO ()
computeResult (Exercise{input, parser, first, second}) =
    case parse parser "" input of
        Left err -> error (show err)
        Right x -> do
            putStr "First: "
            print (first x)
            putStr "Second: "
            print (second x)
