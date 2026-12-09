module Card (Card (..), initCard) where

data Card = Card
    { cardSuitIndex :: Maybe Int
    , cardRank :: Maybe Int
    , cardOrder :: Int
    , cardPossibleSuits :: [Int]
    , cardPossibleRanks :: [Int]
    }
    deriving (Show)

-- TODO: don't hardcode 5 suits.
initCard :: Maybe Int -> Maybe Int -> Int -> Card
initCard suitIndex rank order =
    Card
        { cardSuitIndex = suitIndex
        , cardRank = rank
        , cardOrder = order
        , cardPossibleSuits = [0, 1, 2, 3, 4]
        , cardPossibleRanks = [1, 2, 3, 4, 5]
        }
