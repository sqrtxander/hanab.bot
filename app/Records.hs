{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Records (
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

import Client.Records (GameInit (..))
import Data.Aeson
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq

-- TODO: move `class Strategy...` back into Strategy.hs and resolve cyclical dependency
class Strategy s where
    type CardInfo s
    type PlayerInfo s
    type GameInfo s
    initCardInfo :: CardInfo s
    initPlayerInfo :: PlayerInfo s
    initGameInfo :: GameInfo s
    decideMove :: Game s -> Value

---

type ShowInfo s = (Show (CardInfo s), Show (PlayerInfo s), Show (GameInfo s))

type Bot s = (Strategy s, ShowInfo s)

data StrategyGame = forall s. (Bot s) => StrategyGame (Game s)

data Game s = Game
    { gameClueTokens :: Int
    , gameStrikes :: Int
    , gamePlayers :: Seq (Player s)
    , gameDeckRemaining :: Int
    , gameOurPlayerIndex :: Int
    , gamePlayStacks :: Seq Int
    , gameDiscardPile :: Seq (Card s)
    , gameTurn :: Int
    , gameCurrentPlayerIndex :: Int
    , gameTableID :: Int
    , gameStrategy :: GameInfo s
    }
deriving instance (ShowInfo s) => Show (Game s)

data Player s = Player
    { playerName :: String
    , playerHand :: Seq (Card s)
    , playerStrategy :: PlayerInfo s
    }
deriving instance (ShowInfo s) => Show (Player s)

data Card s = Card
    { cardSuitIndex :: Maybe Int
    , cardRank :: Maybe Int
    , cardOrder :: Int
    , cardPossibleSuits :: [Int]
    , cardPossibleRanks :: [Int]
    , cardStrategy :: CardInfo s
    }
deriving instance (ShowInfo s) => Show (Card s)

initGame :: forall s. (Strategy s) => Int -> GameInit -> Game s
initGame tableID GameInit{..} =
    Game
        { gameClueTokens = 8
        , gameStrikes = 0
        , gamePlayers = Seq.fromList $ map initPlayer gameInitPlayerNames
        , gameDeckRemaining = 50
        , gameOurPlayerIndex = gameInitOurPlayerIndex
        , gamePlayStacks = Seq.replicate 5 0
        , gameDiscardPile = Seq.empty
        , gameTurn = 1
        , gameCurrentPlayerIndex = 0
        , gameTableID = tableID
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
