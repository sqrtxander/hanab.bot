module Player (Player) where

import Card (Card)

data Player = Player
    { index :: Int
    , name :: String
    , hand :: [Card]
    }

