module Card (Card) where

data Suit = Red | Yellow | Green | Blue | Purple

data Card = Card
    { suit :: Suit
    , rank :: Int
    , touched :: Bool
    , just_touched :: Bool
    , possible_suits :: [Suit]
    , possibleRanks :: [Int]
    , revealed :: Bool
    , played :: Bool
    , discarded :: Bool
    , failed :: Bool
    }
