module Player (Player (..), initPlayer) where

import Card (Card)

data Player = Player
    { playerIndex :: Int
    , playerName :: String
    , playerHand :: [Card]
    }
    deriving (Show)

initPlayer :: Int -> String -> Player
initPlayer index name = Player index name []
