module Card (Card (..), initCard) where

data Card = Card
    { cardSuitIndex :: Int
    , cardRank :: Int
    , cardOrder :: Int
    , cardTouched :: Bool
    , cardJustTouched :: Bool
    , cardPossibleSuits :: [Int]
    , cardPossibleRanks :: [Int]
    }
    deriving (Show)

-- TODO: don't hardcode 5 suits.
initCard :: Int -> Int -> Int -> Card
initCard suitIndex rank order =
    Card
        { cardSuitIndex = suitIndex
        , cardRank = rank
        , cardOrder = order
        , cardTouched = False
        , cardJustTouched = False
        , cardPossibleSuits = [0, 1, 2, 3, 4]
        , cardPossibleRanks = [1, 2, 3, 4, 5]
        }
