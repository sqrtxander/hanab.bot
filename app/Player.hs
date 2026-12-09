module Player (Player (..), initPlayer) where

import Card (Card)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq

data Player = Player
    { playerIndex :: Int
    , playerName :: String
    , playerHand :: Seq Card
    }
    deriving (Show)

initPlayer :: Int -> String -> Player
initPlayer index name = Player index name Seq.empty
