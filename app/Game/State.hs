{-# LANGUAGE RecordWildCards #-}

module Game.State (
    numUnseenCopies,
    discardedCount,
    isKnownPlayable,
    isKnownTrash,
    isStranded,
    getCardByOrder,
) where

import Game.Functions (copiesOfRank)
import GameEvents (CardIdentity (..))
import Strategy

import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Sequence qualified as Seq

{- | inCardIdentity cardIdentity card

Comparison with card against cardIdentity
-}
isCardIdentity :: forall s. (Bot s) => CardIdentity -> Card s -> Bool
isCardIdentity CardIdentity{..} Card{..} =
    Just cardIdentityRank == cardRank
        && Just cardIdentitySuitIndex == cardSuitIndex

{- | numUnseenCopies game identity

The number of copies of a card yet to be seen.
-}
numUnseenCopies :: forall s. (Bot s) => Game s -> CardIdentity -> Int
numUnseenCopies game identity =
    fromMaybe 0 (Map.lookup identity (gameRemainingCardIdentities game))

numUnseenCopiesBy :: forall s. (Bot s) => Game s -> CardIdentity -> Int -> Int
numUnseenCopiesBy game@Game{..} identity playerIndex =
    let hand = playerHand (Seq.index gamePlayers playerIndex)
        copiesInHand = length $ Seq.filter (isCardIdentity identity) hand
     in copiesInHand + numUnseenCopies game identity

{- | discardedCount game cardIdentity

The number of copies of cardIdentity in the discard pile.
-}
discardedCount :: forall s. (Bot s) => Game s -> CardIdentity -> Int
discardedCount Game{..} identity =
    length $
        Seq.filter
            (isCardIdentity identity)
            gameDiscardPile

{- | isKnownPlayable game card playerIndex

Every possible card would play on the stacks right now.
-}
isKnownPlayable :: forall s. (Bot s) => Game s -> Card s -> Int -> Bool
isKnownPlayable game@Game{..} Card{..} playerIndex =
    not (null cardPossibleSuits)
        && not (null cardPossibleRanks)
        && and
            [ Seq.index gamePlayStacks suit + 1 == rank
            | suit <- cardPossibleSuits
            , rank <- cardPossibleRanks
            , numUnseenCopiesBy game (CardIdentity rank suit) playerIndex > 0
            ]

{- | isKnownTrash game card playerIndex

Every possible card has been played or can never be played.
-}
isKnownTrash :: forall s. (Bot s) => Game s -> Card s -> Int -> Bool
isKnownTrash game@Game{..} Card{..} playerIndex =
    not (null cardPossibleSuits)
        && not (null cardPossibleRanks)
        && and
            [ (rank <= Seq.index gamePlayStacks suit)
                || isStranded game (CardIdentity rank suit)
            | suit <- cardPossibleSuits
            , rank <- cardPossibleRanks
            , numUnseenCopiesBy game (CardIdentity rank suit) playerIndex > 0
            ]

{- | isStranded game cardIdentity

All copies of a lower rank in this suit have been discarded.
-}
isStranded :: forall s. (Bot s) => Game s -> CardIdentity -> Bool
isStranded game CardIdentity{..} =
    or
        [ discardedCount game (CardIdentity rank cardIdentitySuitIndex) == copiesOfRank rank
        | rank <- [1 .. cardIdentityRank - 1]
        ]

{- | getCardByOrder game order

Get a card across player's hands by its order.
-}
getCardByOrder :: forall s. (Bot s) => Game s -> Int -> Maybe (Card s)
getCardByOrder Game{..} order =
    listToMaybe
        [ card
        | player <- toList gamePlayers
        , card <- toList (playerHand player)
        , cardOrder card == order
        ]
