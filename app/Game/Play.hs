{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Shared rules-level game updates. Strategies apply these inside interpret,
then compare the pre-event game with the post-rules game.
-}
module Game.Play (
    applyDraw,
    applyClue,
    applyDiscard,
    applyPlay,
    applyMisplay,
    applyTurn,
) where

import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import GameEvents
import Strategy

applyDraw :: forall s. (Strategy s) => Game s -> DrawEvent -> Game s
applyDraw game@Game{..} DrawEvent{..} =
    game
        { gameDeckRemaining = gameDeckRemaining - 1
        , gameRemainingCardIdentities = gameRemainingCardIdentities'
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
    gameRemainingCardIdentities' = case drawEventIdentity of
        Nothing -> gameRemainingCardIdentities
        Just identity -> Map.update (\n -> Just (n - 1)) identity gameRemainingCardIdentities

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
applyDiscard game@Game{..} DiscardEvent{..} =
    addCardToDiscard
        discardEventOrder
        discardEventIdentity
        ( removeCardFromHand
            discardEventOrder
            discardEventPlayerIndex
            game
                { gameClueTokens = gameClueTokens + 1
                , gameRemainingCardIdentities = gameRemainingCardIdentities'
                }
        )
  where
    gameRemainingCardIdentities'
        | discardEventPlayerIndex == gameOurPlayerIndex =
            Map.update (\n -> Just (n - 1)) discardEventIdentity gameRemainingCardIdentities
        | otherwise = gameRemainingCardIdentities

applyPlay :: forall s. (Strategy s) => Game s -> PlayEvent -> Game s
applyPlay game@Game{..} PlayEvent{..} =
    addCardToStacks
        playEventIdentity
        ( removeCardFromHand
            playEventOrder
            playEventPlayerIndex
            game
                { gameClueTokens = gameClueTokens'
                , gameRemainingCardIdentities = gameRemainingCardIdentities'
                }
        )
  where
    gameClueTokens' = case cardIdentityRank playEventIdentity of
        5 -> gameClueTokens + 1
        _ -> gameClueTokens

    gameRemainingCardIdentities'
        | playEventPlayerIndex == gameOurPlayerIndex =
            Map.update (\n -> Just (n - 1)) playEventIdentity gameRemainingCardIdentities
        | otherwise = gameRemainingCardIdentities

applyMisplay :: forall s. (Strategy s) => Game s -> MisplayEvent -> Game s
applyMisplay game@Game{..} MisplayEvent{..} =
    addCardToDiscard
        misplayEventOrder
        misplayEventIdentity
        ( removeCardFromHand
            misplayEventOrder
            misplayEventPlayerIndex
            game
                { gameStrikes = gameStrikes + 1
                , gameRemainingCardIdentities = gameRemainingCardIdentities'
                }
        )
  where
    gameRemainingCardIdentities'
        | misplayEventPlayerIndex == gameOurPlayerIndex =
            Map.update (\n -> Just (n - 1)) misplayEventIdentity gameRemainingCardIdentities
        | otherwise = gameRemainingCardIdentities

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
