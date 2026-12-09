{-# LANGUAGE RecordWildCards #-}

module Game (Game (..), initGame, ourPlayer) where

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
    , gamePlayStacks :: Seq Int
    , gameDiscardPile :: [Card]
    , gameTurn :: Int
    , gameCurrentPlayerIndex :: Int
    , gameTableID :: Int
    }
    deriving (Show)

initGame :: Int -> GameInit -> Game
initGame tableID GameInit{..} =
    Game
        { gameClueTokens = 8
        , gameStrikes = 0
        , gamePlayers = Seq.fromList $ map (initPlayer 0) gameInitPlayerNames
        , gameDeckRemaining = 50
        , gameOurPlayerIndex = gameInitOurPlayerIndex
        , gamePlayStacks = Seq.replicate 5 0
        , gameDiscardPile = []
        , gameTurn = 1
        , gameCurrentPlayerIndex = 0
        , gameTableID = tableID
        }

ourPlayer :: Game -> Player
ourPlayer Game{..} = Seq.index gamePlayers gameOurPlayerIndex
