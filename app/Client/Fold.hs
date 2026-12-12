{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The pure, rules-level fold over game events. No IO, no WebSocket: the
client calls this after parsing a @gameState@ frame.
-}
module Client.Fold (
    applyGameEvent,
) where

import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Game
import Strategy

{- | Merge gameNewNotes into gameNotes and clear the delta buffer.
Run before each event so interpret always starts with an empty gameNewNotes
and a complete gameNotes.
-}
commitNewNotes :: Game s -> Game s
commitNewNotes game@Game{..} =
    game
        { gameNotes =
            Map.unionWith
                ( \(CardNote turn newText) (CardNote _ oldText) ->
                    CardNote turn $ oldText ++ "|" ++ formatNote (CardNote turn newText)
                )
                gameNewNotes
                gameNotes
        , gameNewNotes = Map.empty
        }

{- | Snapshot current possibles onto Card for the next event's before/after
compare.
-}
syncLastPossibles :: forall s. (Bot s) => Game s -> Int -> Game s
syncLastPossibles game@Game{..} receiverIndex =
    game
        { gamePlayers = gamePlayers'
        }
  where
    syncLastPossiblesCard card =
        card
            { cardPrevPossibleSuits = cardPossibleSuits card
            , cardPrevPossibleRanks = cardPossibleRanks card
            }
    gamePlayers' =
        Seq.adjust'
            (\p -> p{playerHand = fmap syncLastPossiblesCard (playerHand p)})
            receiverIndex
            gamePlayers

{- | Commit pending notes, then apply one event (rules update + interpret).
After this, gameNewNotes holds only notes from that interpret.
-}
applyGameEvent :: forall s. (Bot s) => Game s -> GameEvent -> (Game s, [String])
applyGameEvent game = handleGameEvent (commitNewNotes game)

handleGameEvent :: forall s. (Bot s) => Game s -> GameEvent -> (Game s, [String])
handleGameEvent game@Game{..} (Draw ev@DrawEvent{..}) =
    ( interpretDraw
        game
            { gameDeckRemaining = gameDeckRemaining - 1
            , gamePlayers = gamePlayers'
            }
        ev
    , []
    )
  where
    (suitIndex, rank) = case drawEventIdentity of
        Nothing -> (Nothing, Nothing)
        Just CardIdentity{..} -> (Just cardIdentitySuitIndex, Just cardIdentityRank)
    card = initCard suitIndex rank drawEventOrder
    gamePlayers' = Seq.adjust' (\p -> p{playerHand = card Seq.<| playerHand p}) drawEventPlayerIndex gamePlayers
handleGameEvent game@Game{..} (Clue ev@ClueEvent{..}) =
    ( syncLastPossibles
        ( interpretClue
            game
                { gameClueTokens = gameClueTokens - 1
                , gamePlayers = gamePlayers'
                }
            ev
        )
        clueEventReceiverIndex
    , []
    )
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
handleGameEvent game@Game{..} (Discard ev@DiscardEvent{..}) =
    ( interpretDiscard
        (addCardToDiscard' $ removeCardFromHand' game{gameClueTokens = gameClueTokens + 1})
        ev
    , []
    )
  where
    removeCardFromHand' = removeCardFromHand discardEventOrder discardEventPlayerIndex
    addCardToDiscard' = addCardToDiscard discardEventOrder discardEventIdentity
handleGameEvent game@Game{..} (Play ev@PlayEvent{..}) =
    ( interpretPlay
        (addCardToStacks' $ removeCardFromHand' game{gameClueTokens = gameClueTokens'})
        ev
    , []
    )
  where
    gameClueTokens' = case cardIdentityRank playEventIdentity of
        5 -> gameClueTokens + 1
        _ -> gameClueTokens
    removeCardFromHand' = removeCardFromHand playEventOrder playEventPlayerIndex
    addCardToStacks' = addCardToStacks playEventIdentity
handleGameEvent game@Game{..} (Misplay ev@MisplayEvent{..}) =
    ( interpretMisplay
        (addCardToDiscard' $ removeCardFromHand' game{gameStrikes = gameStrikes + 1})
        ev
    , []
    )
  where
    removeCardFromHand' = removeCardFromHand misplayEventOrder misplayEventPlayerIndex
    addCardToDiscard' = addCardToDiscard misplayEventOrder misplayEventIdentity
handleGameEvent game (Turn ev@TurnEvent{..}) =
    ( interpretTurn
        game
            { gameTurn = turnEventTurn
            , gameCurrentPlayerIndex = turnEventCurrentPlayerIndex
            }
        ev
    , []
    )
handleGameEvent game (UnknownEvent event obj) =
    (game, ["Ignored unknown game event: " ++ event ++ " " ++ show obj])

removeCardFromHand :: forall s. (Bot s) => Int -> Int -> Game s -> Game s
removeCardFromHand order playerIndex game@Game{..} =
    game{gamePlayers = gamePlayers'}
  where
    gamePlayers' =
        Seq.adjust'
            (\p -> p{playerHand = Seq.filter (\c -> cardOrder c /= order) (playerHand p)})
            playerIndex
            gamePlayers

addCardToDiscard :: forall s. (Bot s) => Int -> CardIdentity -> Game s -> Game s
addCardToDiscard order CardIdentity{..} game@Game{..} =
    game{gameDiscardPile = gameDiscardPile'}
  where
    gameDiscardPile' =
        initCard
            (Just cardIdentitySuitIndex)
            (Just cardIdentityRank)
            order
            Seq.<| gameDiscardPile

addCardToStacks :: forall s. (Bot s) => CardIdentity -> Game s -> Game s
addCardToStacks CardIdentity{..} game@Game{..} =
    game{gamePlayStacks = gamePlayStacks'}
  where
    gamePlayStacks' =
        Seq.adjust'
            (const cardIdentityRank)
            cardIdentitySuitIndex
            gamePlayStacks
