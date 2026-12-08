{-# LANGUAGE RecordWildCards #-}

module Game (Game (..), initGame) where

import Card (Card)
import Client.Records (GameInit (..))
import Player (Player, initPlayer)

import Data.Sequence (Seq)
import Data.Sequence qualified as Seq

data Game = Game
    { gameClueTokens :: Int
    , gameStrikes :: Int
    , gamePlayers :: Seq Player
    , gameDeckRemaining :: Int
    , gameOurPlayerIndex :: Int
    , gamePlayStacks :: [Int]
    , gameDiscardPile :: [Card]
    , gameTurn :: Int
    , gameCurrentPlayerIndex :: Int
    }
    deriving (Show)

initGame :: GameInit -> Game
initGame GameInit{..} =
    Game
        { gameClueTokens = 8
        , gameStrikes = 0
        , gamePlayers = Seq.fromList $ map (initPlayer 0) gameInitPlayerNames
        , gameDeckRemaining = 50
        , gameOurPlayerIndex = gameInitOurPlayerIndex
        , gamePlayStacks = [0, 0, 0, 0, 0]
        , gameDiscardPile = []
        , gameTurn = 1
        , gameCurrentPlayerIndex = 0
        }
