{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeFamilies #-}

module Strategy.RefSieve (RefSieve) where

import Data.Sequence qualified as Seq
import Game (Clue (..), ClueEvent (..), Move (..))
import Strategy

data RefSieveCard = RefSieveCard
    { refSieveCardClued :: Bool
    , refSieveCardChop :: Bool
    }
    deriving (Show)

data RefSievePlayer = RefSievePlayer
    {
    }
    deriving (Show)

data RefSieveGame = RefSieveGame
    {
    }
    deriving (Show)

refSieveInterpretClue :: Game RefSieve -> ClueEvent -> Game RefSieve
refSieveInterpretClue game ClueEvent{clueEventClue = ColorClue color, ..} = game
refSieveInterpretClue game ClueEvent{clueEventClue = RankClue rank, ..} = game

refSieveDecideMove :: Game RefSieve -> Move
refSieveDecideMove g@Game{..}
    | gameClueTokens == 0 =
        MDiscard
            { moveOrder = cardOrder (Seq.index (playerHand $ ourPlayer g) 0)
            }
    | otherwise = case cardRank (Seq.index (playerHand $ Seq.index gamePlayers receiverIndex) 0) of
        Nothing -> MDiscard{moveOrder = cardOrder (Seq.index (playerHand $ ourPlayer g) 0)}
        Just clueRank -> MClue{moveReceiverIndex = receiverIndex, moveClue = RankClue clueRank}
  where
    receiverIndex = (gameOurPlayerIndex + 1) `mod` Seq.length gamePlayers

-- interpretDiscard :: Game -> DiscardEvent -> Game

data RefSieve

instance Strategy RefSieve where
    type CardInfo RefSieve = RefSieveCard
    type PlayerInfo RefSieve = RefSievePlayer
    type GameInfo RefSieve = RefSieveGame
    initCardInfo = RefSieveCard{refSieveCardClued = False, refSieveCardChop = False}
    initPlayerInfo = RefSievePlayer{}
    initGameInfo = RefSieveGame{}
    decideMove = refSieveDecideMove
