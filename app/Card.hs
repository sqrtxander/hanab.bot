module Card (Card (..), initCard) where

data Card = Card
    { cardSuitIndex :: Int
    , cardRank :: Int
    , cardTouched :: Bool
    , cardJustTouched :: Bool
    , cardPossibleSuits :: [Int]
    , cardPossibleRanks :: [Int]
    , cardRevealed :: Bool
    , cardPlayed :: Bool
    , cardDiscarded :: Bool
    , cardFailed :: Bool
    }
    deriving (Show)

-- TODO: don't hardcode 5 suits.
initCard :: Int -> Int -> Card
initCard suitIndex rank =
    Card
        { cardSuitIndex = suitIndex
        , cardRank = rank
        , cardTouched = False
        , cardJustTouched = False
        , cardPossibleSuits = [0, 1, 2, 3, 4]
        , cardPossibleRanks = [1, 2, 3, 4, 5]
        , cardRevealed = False
        , cardPlayed = False
        , cardDiscarded = False
        , cardFailed = False
        }
