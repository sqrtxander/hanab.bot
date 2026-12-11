module Main (main) where

import Strategy.TestRefSieve qualified
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main =
    defaultMain $
        testGroup
            "hanab-bot"
            [ Strategy.TestRefSieve.tests
            ]
