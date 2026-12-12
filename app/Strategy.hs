{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Strategy (
    Strategy (..),
    ShowInfo,
    Bot,
    StrategyGame (..),
    Game (..),
    Player (..),
    Card (..),
    initGame,
    ourPlayer,
    initPlayer,
    initCard,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Game.Functions (copiesOfRank)
import GameEvents (
    CardIdentity (..),
    CardNote,
    ClueEvent,
    DiscardEvent,
    DrawEvent,
    MisplayEvent,
    Move,
    PlayEvent,
    TurnEvent,
 )

class Strategy s where
    type CardInfo s
    type PlayerInfo s
    type GameInfo s
    initCardInfo :: CardInfo s
    initPlayerInfo :: PlayerInfo s
    initGameInfo :: GameInfo s
    interpretClue :: Game s -> ClueEvent -> Game s
    interpretDiscard :: Game s -> DiscardEvent -> Game s
    interpretPlay :: Game s -> PlayEvent -> Game s
    interpretMisplay :: Game s -> MisplayEvent -> Game s
    interpretDraw :: Game s -> DrawEvent -> Game s
    interpretTurn :: Game s -> TurnEvent -> Game s
    decideMove :: Game s -> Move

type ShowInfo s = (Show (CardInfo s), Show (PlayerInfo s), Show (GameInfo s))

type Bot s = (Strategy s, ShowInfo s)

data StrategyGame = forall s. (Bot s) => StrategyGame (Game s)

data Game s = Game
    { gameClueTokens :: Int
    , gameStrikes :: Int
    , gamePlayers :: Seq (Player s)
    , gameDeckRemaining :: Int
    , gameRemainingCardIdentities :: Map CardIdentity Int
    , gameOurPlayerIndex :: Int
    , gamePlayStacks :: Seq Int
    , gameDiscardPile :: Seq (Card s)
    , gameTurn :: Int
    , gameCurrentPlayerIndex :: Int
    , gameTableID :: Int
    , gameNotes :: Map Int CardNote
    , gameNewNotes :: Map Int CardNote
    , gameStrategy :: GameInfo s
    }

data Player s = Player
    { playerName :: String
    , playerHand :: Seq (Card s)
    , playerStrategy :: PlayerInfo s
    }

data Card s = Card
    { cardSuitIndex :: Maybe Int
    , cardRank :: Maybe Int
    , cardOrder :: Int
    , cardPossibleSuits :: [Int]
    , cardPossibleRanks :: [Int]
    , cardStrategy :: CardInfo s
    }

deriving instance (ShowInfo s) => Show (Game s)
deriving instance (ShowInfo s) => Show (Player s)
deriving instance (ShowInfo s) => Show (Card s)

initGame :: forall s. (Strategy s) => Int -> [String] -> Int -> Game s
initGame tableID playerNames ourPlayerIndex =
    Game
        { gameClueTokens = 8
        , gameStrikes = 0
        , gamePlayers = Seq.fromList (map initPlayer playerNames)
        , gameDeckRemaining = 50
        , gameRemainingCardIdentities =
            Map.fromList
                [ (CardIdentity rank suit, copiesOfRank rank)
                | rank <- [1, 2, 3, 4, 5]
                , suit <- [0, 1, 2, 3, 4]
                ]
        , gameOurPlayerIndex = ourPlayerIndex
        , gamePlayStacks = Seq.replicate 5 0
        , gameDiscardPile = Seq.empty
        , gameTurn = 1
        , gameCurrentPlayerIndex = 0
        , gameTableID = tableID
        , gameNotes = Map.empty
        , gameNewNotes = Map.empty
        , gameStrategy = initGameInfo @s
        }

ourPlayer :: forall s. (Strategy s) => Game s -> Player s
ourPlayer Game{..} = Seq.index gamePlayers gameOurPlayerIndex

initPlayer :: forall s. (Strategy s) => String -> Player s
initPlayer name =
    Player
        { playerName = name
        , playerHand = Seq.empty
        , playerStrategy = initPlayerInfo @s
        }

-- TODO: don't hardcode 5 suits.
initCard :: forall s. (Strategy s) => Maybe Int -> Maybe Int -> Int -> Card s
initCard suitIndex rank order =
    Card
        { cardSuitIndex = suitIndex
        , cardRank = rank
        , cardOrder = order
        , cardPossibleSuits = [0, 1, 2, 3, 4]
        , cardPossibleRanks = [1, 2, 3, 4, 5]
        , cardStrategy = initCardInfo @s
        }
