{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeFamilies #-}

module Strategy.RefSieve (RefSieve) where

import Client.Records
import Data.Aeson
import Data.Sequence qualified as Seq
import Records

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

refSieveDecideMove :: Game RefSieve -> Value
refSieveDecideMove g@Game{..}
    | gameClueTokens == 0 =
        object
            [ "type" .= ("discard" :: String)
            , "order" .= cardOrder (Seq.index (playerHand $ ourPlayer g) 0)
            ]
    | otherwise =
        object
            [ "type" .= ("clue" :: String)
            , "receiverIndex" .= receiverIndex
            , "clue"
                .= object
                    [ "type" .= ("rank" :: String)
                    , "rank" .= clueRank
                    ]
            ]
  where
    receiverIndex = (gameOurPlayerIndex + 1) `mod` Seq.length gamePlayers
    clueRank = cardRank $ Seq.index (playerHand $ Seq.index gamePlayers receiverIndex) 0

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
