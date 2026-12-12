{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Shared rules-level game updates. Strategies apply these inside interpret,
then compare the pre-event game with the post-rules game.
-}
module Strategy.Rules (
    applyDraw,
    applyClue,
    applyDiscard,
    applyPlay,
    applyMisplay,
    applyTurn,
) where

import Data.Sequence qualified as Seq
import Game
import Strategy

applyDraw :: forall s. (Strategy s) => Game s -> DrawEvent -> Game s
applyDraw game@Game{..} DrawEvent{..} =
    game
        { gameDeckRemaining = gameDeckRemaining - 1
        , gamePlayers = gamePlayers'
        }
  where
    (suitIndex, rank) = case drawEventIdentity of
        Nothing -> (Nothing, Nothing)
        Just CardIdentity{..} -> (Just cardIdentitySuitIndex, Just cardIdentityRank)
    card = initCard suitIndex rank drawEventOrder
    gamePlayers' =
        Seq.adjust'
            (\p -> p{playerHand = card Seq.<| playerHand p})
            drawEventPlayerIndex
            gamePlayers

applyClue :: forall s. (Strategy s) => Game s -> ClueEvent -> Game s
applyClue game@Game{..} ClueEvent{..} =
    game
        { gameClueTokens = gameClueTokens - 1
        , gamePlayers = gamePlayers'
        }
  where
    touched = (`elem` clueEventOrders) . cardOrder
    updateCard card@Card{..} = case clueEventClue of
        RankClue rank
            | touched card -> card{cardRank = Just rank, cardPossibleRanks = [rank]}
            | otherwise -> card{cardPossibleRanks = filter (/= rank) cardPossibleRanks}
        ColorClue color
            | touched card -> card{cardSuitIndex = Just color, cardPossibleSuits = [color]}
            | otherwise -> card{cardPossibleSuits = filter (/= color) cardPossibleSuits}
    gamePlayers' =
        Seq.adjust'
            (\p -> p{playerHand = fmap updateCard (playerHand p)})
            clueEventReceiverIndex
            gamePlayers

applyDiscard :: forall s. (Strategy s) => Game s -> DiscardEvent -> Game s
applyDiscard game DiscardEvent{..} =
    addCardToDiscard
        discardEventOrder
        discardEventIdentity
        ( removeCardFromHand
            discardEventOrder
            discardEventPlayerIndex
            game{gameClueTokens = gameClueTokens game + 1}
        )

applyPlay :: forall s. (Strategy s) => Game s -> PlayEvent -> Game s
applyPlay game PlayEvent{..} =
    addCardToStacks
        playEventIdentity
        ( removeCardFromHand
            playEventOrder
            playEventPlayerIndex
            game{gameClueTokens = gameClueTokens'}
        )
  where
    gameClueTokens' = case cardIdentityRank playEventIdentity of
        5 -> gameClueTokens game + 1
        _ -> gameClueTokens game

applyMisplay :: forall s. (Strategy s) => Game s -> MisplayEvent -> Game s
applyMisplay game MisplayEvent{..} =
    addCardToDiscard
        misplayEventOrder
        misplayEventIdentity
        ( removeCardFromHand
            misplayEventOrder
            misplayEventPlayerIndex
            game{gameStrikes = gameStrikes game + 1}
        )

applyTurn :: forall s. (Strategy s) => Game s -> TurnEvent -> Game s
applyTurn game TurnEvent{..} =
    game
        { gameTurn = turnEventTurn
        , gameCurrentPlayerIndex = turnEventCurrentPlayerIndex
        }

removeCardFromHand :: forall s. (Strategy s) => Int -> Int -> Game s -> Game s
removeCardFromHand order playerIndex game@Game{..} =
    game{gamePlayers = gamePlayers'}
  where
    gamePlayers' =
        Seq.adjust'
            (\p -> p{playerHand = Seq.filter (\c -> cardOrder c /= order) (playerHand p)})
            playerIndex
            gamePlayers

addCardToDiscard :: forall s. (Strategy s) => Int -> CardIdentity -> Game s -> Game s
addCardToDiscard order CardIdentity{..} game@Game{..} =
    game{gameDiscardPile = gameDiscardPile'}
  where
    gameDiscardPile' =
        initCard
            (Just cardIdentitySuitIndex)
            (Just cardIdentityRank)
            order
            Seq.<| gameDiscardPile

addCardToStacks :: forall s. (Strategy s) => CardIdentity -> Game s -> Game s
addCardToStacks CardIdentity{..} game@Game{..} =
    game{gamePlayStacks = gamePlayStacks'}
  where
    gamePlayStacks' =
        Seq.adjust'
            (const cardIdentityRank)
            cardIdentitySuitIndex
            gamePlayStacks
