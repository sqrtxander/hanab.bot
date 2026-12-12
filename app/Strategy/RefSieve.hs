{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Strategy.RefSieve (
    RefSieve,
    RefSievePlayer (..),
    RefSieveCard (..),
) where

import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Sequence qualified as Seq
import Game (
    CardNote (..),
    Clue (..),
    ClueEvent (..),
    DiscardEvent (..),
    DrawEvent (..),
    MisplayEvent (..),
    Move (..),
    PlayEvent (..),
    TurnEvent (..),
 )
import Strategy
import Strategy.Rules (
    applyClue,
    applyDiscard,
    applyDraw,
    applyMisplay,
    applyPlay,
    applyTurn,
 )

data RefSieveCard = RefSieveCard
    { refSieveCardClued :: Bool
    , refSieveCardPTD :: Bool
    , refSieveCardPlayable :: Bool
    }
    deriving (Show)

data RefSievePlayer = RefSievePlayer
    { refSievePlayerChopIndex :: Maybe Int
    , refSievePlayerCluedSince :: Bool
    , refSievePlayerHasSafe :: Bool
    }
    deriving (Show)

data RefSieveGame = RefSieveGame
    {
    }
    deriving (Show)

-- | Every possible suit/rank identity would play on the stacks right now.
refSieveIsKnownPlayable :: Game RefSieve -> Card RefSieve -> Bool
refSieveIsKnownPlayable Game{..} Card{..} =
    not (null cardPossibleSuits)
        && not (null cardPossibleRanks)
        && and
            [ Seq.index gamePlayStacks suit + 1 == rank
            | suit <- cardPossibleSuits
            , rank <- cardPossibleRanks
            ]

refSieveCopiesOfRank :: Int -> Int
refSieveCopiesOfRank 1 = 3
refSieveCopiesOfRank 5 = 1
refSieveCopiesOfRank rank
    | rank >= 2 && rank <= 4 = 2
    | otherwise = 0

refSieveDiscardedCount :: Game RefSieve -> Int -> Int -> Int
refSieveDiscardedCount Game{..} suit rank =
    length $
        Seq.filter
            (\c -> cardSuitIndex c == Just suit && cardRank c == Just rank)
            gameDiscardPile

-- | All copies of a lower ranked card of the same suit have been discarded.
refSieveIsStranded :: Game RefSieve -> Int -> Int -> Bool
refSieveIsStranded game suit rank =
    or
        [ refSieveDiscardedCount game suit rank' == refSieveCopiesOfRank rank'
        | rank' <- [1 .. rank - 1]
        ]

-- | Every possible suit/rank identity has already been played on its stack.
refSieveIsKnownTrash :: Game RefSieve -> Card RefSieve -> Bool
refSieveIsKnownTrash game@Game{..} Card{..} =
    not (null cardPossibleSuits)
        && not (null cardPossibleRanks)
        && and
            [ rank <= Seq.index gamePlayStacks suit || refSieveIsStranded game suit rank
            | suit <- cardPossibleSuits
            , rank <- cardPossibleRanks
            ]

-- | True when the hand has a known play or a known safe discard.
refSieveHasSafeAction :: Game RefSieve -> Seq.Seq (Card RefSieve) -> Bool
refSieveHasSafeAction game =
    any $ \card ->
        let RefSieveCard{..} = cardStrategy card
         in refSieveCardPlayable
                || refSieveIsKnownPlayable game card
                || refSieveIsKnownTrash game card

-- | Clear playable when the card is known trash.
refSieveClearPlayableIfKnownTrash :: Game RefSieve -> Card RefSieve -> Card RefSieve
refSieveClearPlayableIfKnownTrash game card
    | refSieveIsKnownTrash game card =
        card{cardStrategy = (cardStrategy card){refSieveCardPlayable = False}}
    | otherwise = card

refSieveCardByOrder :: Game RefSieve -> Int -> Maybe (Card RefSieve)
refSieveCardByOrder Game{..} order =
    listToMaybe
        [ card
        | player <- toList gamePlayers
        , card <- toList (playerHand player)
        , cardOrder card == order
        ]

-- | True when this remaining card is known trash now and was not before the event.
refSieveNewlyKnownTrash :: Game RefSieve -> Game RefSieve -> Card RefSieve -> Bool
refSieveNewlyKnownTrash before after card =
    refSieveIsKnownTrash after card
        && case refSieveCardByOrder before (cardOrder card) of
            Just beforeCard -> not (refSieveIsKnownTrash before beforeCard)
            Nothing -> True

refSieveKtNotes :: Game RefSieve -> Game RefSieve -> Map.Map Int CardNote
refSieveKtNotes before after@Game{..} =
    Map.fromList
        [ (cardOrder card, CardNote gameTurn "[kt]")
        | player <- toList gamePlayers
        , card <- toList (playerHand player)
        , refSieveNewlyKnownTrash before after card
        ]

refSieveIsUnclued :: Card RefSieve -> Bool
refSieveIsUnclued = not . refSieveCardClued . cardStrategy

refSieveEnumerateHand :: Seq.Seq (Card RefSieve) -> Seq.Seq (Int, Card RefSieve)
refSieveEnumerateHand hand =
    Seq.zip (Seq.fromList [0 .. Seq.length hand - 1]) hand

refSieveIndexesWhere ::
    (Card RefSieve -> Bool) ->
    Seq.Seq (Card RefSieve) ->
    Seq.Seq Int
refSieveIndexesWhere keep hand =
    fst <$> Seq.filter (keep . snd) (refSieveEnumerateHand hand)

refSieveUncluedIndexes :: Seq.Seq (Card RefSieve) -> Seq.Seq Int
refSieveUncluedIndexes = refSieveIndexesWhere refSieveIsUnclued

refSieveNewlyTouchedIndexes ::
    (Card RefSieve -> Bool) ->
    Seq.Seq (Card RefSieve) ->
    Seq.Seq Int
refSieveNewlyTouchedIndexes isMatch =
    refSieveIndexesWhere (\card -> refSieveIsUnclued card && isMatch card)

refSieveNotTouchedIndexes :: [Int] -> Seq.Seq (Card RefSieve) -> Seq.Seq Int
refSieveNotTouchedIndexes orders =
    refSieveIndexesWhere (\card -> refSieveIsUnclued card && cardOrder card `notElem` orders)

-- | Fill-in Clue: an already-clued touched card is known playable or known trash.
refSieveIsFillIn :: Game RefSieve -> [Int] -> Seq.Seq (Card RefSieve) -> Bool
refSieveIsFillIn game orders =
    any
        ( \card ->
            cardOrder card `elem` orders
                && not (refSieveIsUnclued card)
                && (refSieveIsKnownPlayable game card || refSieveIsKnownTrash game card)
        )

refSieveUncluedRightOf :: Seq.Seq Int -> Int -> Maybe Int
refSieveUncluedRightOf unclued idx =
    case Seq.findIndexL (> idx) unclued of
        Just i -> Just (Seq.index unclued i)
        Nothing -> Nothing

refSieveUncluedLeftOfWrap :: Seq.Seq Int -> Int -> Maybe Int
refSieveUncluedLeftOfWrap unclued focus = do
    pos <- Seq.elemIndexL focus unclued
    let prevPos =
            if pos == 0
                then Seq.length unclued - 1
                else pos - 1
    pure (Seq.index unclued prevPos)

refSieveUncluedRightOfWrap :: Seq.Seq Int -> Int -> Maybe Int
refSieveUncluedRightOfWrap unclued target = do
    pos <- Seq.elemIndexL target unclued
    let nextPos =
            if pos == Seq.length unclued - 1
                then 0
                else pos + 1
    pure (Seq.index unclued nextPos)

-- | Leftmost newly touched card to the right of chop, else leftmost newly touched.
refSievePlayFocusIndex :: Maybe Int -> Seq.Seq Int -> Maybe Int
refSievePlayFocusIndex chopIndex newlyTouched
    | null newlyTouched = Nothing
    | otherwise =
        let rightOfChop = case chopIndex of
                Nothing -> Seq.empty
                Just c -> Seq.filter (> c) newlyTouched
         in Just . minimum $
                if null rightOfChop then newlyTouched else rightOfChop

-- | Previously unclued card to the left of the focus, wrapping.
refSievePlayTargetIndex :: Seq.Seq Int -> Maybe Int -> Maybe Int
refSievePlayTargetIndex unclued focusIndex =
    focusIndex >>= refSieveUncluedLeftOfWrap unclued

-- | Leftmost unclued untouched card on or right of chop; Nothing locks.
refSievePlayChopIndex :: Maybe Int -> Seq.Seq Int -> Maybe Int
refSievePlayChopIndex chopIndex notTouchedIndexes =
    let onOrRightOfChop = case chopIndex of
            Nothing -> Seq.empty
            Just c -> Seq.filter (>= c) notTouchedIndexes
     in if null onOrRightOfChop
            then Nothing
            else Just (minimum onOrRightOfChop)

refSieveOnOrRightOfChop :: Maybe Int -> Int -> Bool
refSieveOnOrRightOfChop chopIndex idx = case chopIndex of
    Just c -> idx >= c
    Nothing -> False

-- | Leftmost valid discard-clue focus on or right of chop.
refSieveDiscardFocusIndex :: Maybe Int -> Seq.Seq Int -> Seq.Seq Int -> Maybe Int
refSieveDiscardFocusIndex chopIndex unclued newlyTouched =
    let isValidFocus idx =
            refSieveOnOrRightOfChop chopIndex idx
                && case refSieveUncluedRightOf unclued idx of
                    Nothing -> True
                    Just target -> target `notElem` newlyTouched
        focusCandidates = Seq.filter isValidFocus newlyTouched
     in if null focusCandidates
            then Nothing
            else Just (minimum focusCandidates)

-- | Previously unclued card to the right of the focus. Nothing means Lock.
refSieveDiscardTargetIndex :: Seq.Seq Int -> Maybe Int -> Maybe Int
refSieveDiscardTargetIndex unclued focusIndex =
    focusIndex >>= refSieveUncluedRightOf unclued

refSieveInterpretClue :: Game RefSieve -> ClueEvent -> Game RefSieve
-- Color clues are (usually) referential play clues
-- The Focus of a Referential Play Clue is the leftmost newly touched card to the right of chop if there is one, otherwise it's the leftmost newly touched card.
--     In the common case where slot #1 is chop, this means that the Focus is the leftmost newly touched card not on slot #1 if there is one, otherwise it's slot #1.
-- The Target of a Referential Play Clue is the previously unclued card to the left of the Focus, wrapping around if necessary.
--     As a consequence, when chop is on slot #1, the only way to give a Wraparound is to give a color clue that newly touches only slot #1. If the clue touches any other previously unclued card, it will be focused on that card instead, so it will not be a Wraparound.
--
-- Mark all clued cards with refSieveCardClued = True
-- Mark the target card with refSieveCardPlayable = True if one exists.
-- Update the receiver's refSievePlayerHasSafe from their hand after the clue.
--
-- Exceptions:
-- Fill-in Clue: We indicate that an already clued card is playable or safe to discard by simply giving a clue that reveals it. Such a clue does not have any additional meaning, even if it touches new cards.
refSieveInterpretClue before ev =
    case clueEventClue ev of
        ColorClue _ -> refSieveInterpretColorClue before (applyClue before ev) ev
        RankClue _ -> refSieveInterpretRankClue before (applyClue before ev) ev

refSieveInterpretColorClue :: Game RefSieve -> Game RefSieve -> ClueEvent -> Game RefSieve
refSieveInterpretColorClue before game@Game{..} ClueEvent{clueEventClue = ColorClue _, ..} =
    game
        { gamePlayers =
            Seq.adjust'
                ( \p ->
                    p
                        { playerHand = updatedHand
                        , playerStrategy =
                            (playerStrategy p)
                                { refSievePlayerHasSafe = refSieveHasSafeAction game updatedHand
                                , refSievePlayerChopIndex = updatedChopIndex
                                }
                        }
                )
                clueEventReceiverIndex
                gamePlayers
        , gameNewNotes = gameNewNotes'
        }
  where
    receiverHand = playerHand (Seq.index gamePlayers clueEventReceiverIndex)
    chopIndex = refSievePlayerChopIndex $ playerStrategy (Seq.index gamePlayers clueEventReceiverIndex)
    isFillIn = refSieveIsFillIn game clueEventOrders receiverHand
    uncluedIndexes = refSieveUncluedIndexes receiverHand
    newTouchedIndexes =
        refSieveNewlyTouchedIndexes (\card -> cardOrder card `elem` clueEventOrders) receiverHand
    notTouchedIndexes = refSieveNotTouchedIndexes clueEventOrders receiverHand
    focusIndex
        | isFillIn = Nothing
        | otherwise = refSievePlayFocusIndex chopIndex newTouchedIndexes
    targetIndex = refSievePlayTargetIndex uncluedIndexes focusIndex
    updateCard idx card@Card{..} =
        let touched = cardOrder `elem` clueEventOrders
            referred = Just idx == targetIndex
            RefSieveCard{..} = cardStrategy
            updated =
                card
                    { cardStrategy =
                        cardStrategy
                            { refSieveCardClued = refSieveCardClued || touched
                            , refSieveCardPlayable = refSieveCardPlayable || referred
                            }
                    }
         in refSieveClearPlayableIfKnownTrash game updated
    updatedHand = Seq.mapWithIndex updateCard receiverHand
    targetOrder = cardOrder . Seq.index receiverHand <$> targetIndex
    updatedChopIndex = refSievePlayChopIndex chopIndex notTouchedIndexes

    playNotes =
        Map.fromList $
            [ (order, CardNote gameTurn "play")
            | Just order <- [targetOrder]
            ]
                ++ [ (cardOrder c, CardNote gameTurn "play")
                   | c <- toList updatedHand
                   , cardOrder c `elem` clueEventOrders
                   , not (refSieveIsUnclued c)
                   , refSieveIsKnownPlayable game c
                   , Just (cardOrder c) /= targetOrder
                   ]
    ktNotes = refSieveKtNotes before game{gamePlayers = updatedPlayers}
    updatedPlayers =
        Seq.adjust'
            (\p -> p{playerHand = updatedHand})
            clueEventReceiverIndex
            gamePlayers
    gameNewNotes' = Map.union ktNotes playNotes
refSieveInterpretColorClue _ game _ = game

-- Rank clues are (usually) referential discard clues
-- The Focus of a Referential Discard Clue is a bit more complicated—although the Focus is usually leftmost, a Referential Discard Clue never means to discard one of the cards it touches.
--     For example, a Referential Discard Clue that newly touches two consecutive cards does not target the right card of the two consecutive cards. That card is touched by the clue. The Target is actually the previously unclued card to the right of that card.
-- The Target of a Referential Discard Clue is the previously unclued card to the right of the Focus. If there is no card to the right of the Focus, then the clue has no target and it means to Lock.
-- The Focus of a Referential Discard Clue is the leftmost newly touched card that's on chop or to the right of chop; ignore cards whose Target (that is, the previously unclued card to the right) is also newly touched. (Referential Discard Clues which only touch cards to the left of chop are currently ill-defined.)
--
-- Mark all clued cards with refSieveCardClued = True
-- Update the player's chop index to the target index. If there is no target update the chop index to Nothing
-- Update the receiver's refSievePlayerHasSafe from their hand after the clue.
--
-- Exceptions:
-- Fill-in Clue: We indicate that an already clued card is playable or safe to discard by simply giving a clue that reveals it. Such a clue does not have any additional meaning, even if it touches new cards.
-- Playable Rank: When all of the cards of a particular rank are playable or trash, a clue of that rank is not a Referential Discard Clue; it just means to play the touched cards.
refSieveInterpretRankClue :: Game RefSieve -> Game RefSieve -> ClueEvent -> Game RefSieve
refSieveInterpretRankClue before game@Game{..} ClueEvent{clueEventClue = RankClue rank, ..} =
    game
        { gamePlayers =
            Seq.adjust'
                ( \p ->
                    p
                        { playerHand = updatedHand
                        , playerStrategy =
                            (playerStrategy p)
                                { refSievePlayerChopIndex = newChopIndex
                                , refSievePlayerHasSafe = refSieveHasSafeAction game updatedHand
                                }
                        }
                )
                clueEventReceiverIndex
                gamePlayers
        , gameNewNotes = gameNewNotes'
        }
  where
    receiver = Seq.index gamePlayers clueEventReceiverIndex
    receiverHand = playerHand receiver
    chopIndex = refSievePlayerChopIndex (playerStrategy receiver)
    isFillIn = refSieveIsFillIn game clueEventOrders receiverHand
    -- Playable Rank: every copy of this rank is currently playable.
    isPlayableRank =
        and
            [ let top = Seq.index gamePlayStacks suit
               in top + 1 == rank
            | suit <- [0, 1, 2, 3, 4]
            ]
    uncluedIndexes = refSieveUncluedIndexes receiverHand
    newTouchedIndexes =
        refSieveNewlyTouchedIndexes (\card -> cardOrder card `elem` clueEventOrders) receiverHand
    focusIndex
        | isFillIn || isPlayableRank = Nothing
        | otherwise = refSieveDiscardFocusIndex chopIndex uncluedIndexes newTouchedIndexes
    targetIndex = refSieveDiscardTargetIndex uncluedIndexes focusIndex
    newChopIndex
        | isFillIn || isPlayableRank = chopIndex
        | otherwise = targetIndex
    updateCard card@Card{..}
        | cardOrder `elem` clueEventOrders =
            refSieveClearPlayableIfKnownTrash game $
                card
                    { cardStrategy =
                        cardStrategy
                            { refSieveCardClued = True
                            , refSieveCardPlayable = refSieveCardPlayable cardStrategy || isPlayableRank
                            }
                    }
        | otherwise =
            refSieveClearPlayableIfKnownTrash game card
    updatedHand = fmap updateCard receiverHand
    playNotes =
        Map.fromList $
            [ (cardOrder c, CardNote gameTurn "play")
            | c <- toList updatedHand
            , cardOrder c `elem` clueEventOrders
            , not (refSieveIsUnclued c)
            , refSieveIsKnownPlayable game c
            ]
    ktNotes = refSieveKtNotes before game{gamePlayers = updatedPlayers}
    updatedPlayers =
        Seq.adjust'
            (\p -> p{playerHand = updatedHand})
            clueEventReceiverIndex
            gamePlayers
    gameNewNotes' = Map.union ktNotes playNotes
refSieveInterpretRankClue _ game _ = game

refSieveInterpretDiscard :: Game RefSieve -> DiscardEvent -> Game RefSieve
refSieveInterpretDiscard before ev =
    let after = applyDiscard before ev
     in after{gameNewNotes = refSieveKtNotes before after}

refSieveInterpretPlay :: Game RefSieve -> PlayEvent -> Game RefSieve
refSieveInterpretPlay before ev =
    game
        { gamePlayers =
            fmap
                updatePlayer
                gamePlayers
        , gameNewNotes = refSieveKtNotes before game
        }
  where
    game@Game{..} = applyPlay before ev
    updatePlayer p@Player{..} =
        let newHand =
                fmap
                    (refSieveClearPlayableIfKnownTrash game)
                    playerHand
         in p
                { playerHand = newHand
                , playerStrategy =
                    playerStrategy
                        { refSievePlayerHasSafe = refSieveHasSafeAction game newHand
                        }
                }

refSieveInterpretMisplay :: Game RefSieve -> MisplayEvent -> Game RefSieve
refSieveInterpretMisplay before ev =
    let after = applyMisplay before ev
     in after{gameNewNotes = refSieveKtNotes before after}

-- | Set the chop index back to 0
refSieveInterpretDraw :: Game RefSieve -> DrawEvent -> Game RefSieve
refSieveInterpretDraw before ev@DrawEvent{..} =
    game
        { gamePlayers =
            Seq.adjust'
                (\p -> p{playerStrategy = (playerStrategy p){refSievePlayerChopIndex = Just 0}})
                drawEventPlayerIndex
                gamePlayers
        }
  where
    game@Game{..} = applyDraw before ev

-- | Grant a player PTD on their chop if they haven't been clued since their last turn
refSieveInterpretTurn :: Game RefSieve -> TurnEvent -> Game RefSieve
refSieveInterpretTurn before ev@TurnEvent{..} =
    game
        { gamePlayers = gamePlayers'
        }
  where
    game@Game{..} = applyTurn before ev
    updateCardPTD val card@Card{..} = card{cardStrategy = cardStrategy{refSieveCardPTD = val}}
    updateHandPTD player@Player{..}
        | refSievePlayerCluedSince playerStrategy = player
        | Just chopIndex <- refSievePlayerChopIndex playerStrategy =
            player
                { playerHand = Seq.adjust' (updateCardPTD True) chopIndex playerHand
                }
        | otherwise = player
    gamePlayers' = Seq.adjust' updateHandPTD turnEventCurrentPlayerIndex gamePlayers

{- | A player is only allowed to discard their chop if they have no alternative safe actions.
If we have a playable card we should play it if the next player has a safe move or their chop is trash / not critical
If a player has a playable card that is neither known playable nor been referentially play clued, we should clue the unclued color to the right of the card provided it is not blocked (would target the wrong card)
If a player has a clued card that is trash but the player doesn't know it's trash, we should send a fill in clue to avoid a bomb
If a player has a critical card on chop, they have no safe move, and there is no other way to get them to play a different card, we should save the card with a referential discard clue (if it works)

If there are 8 clue tokens, you are not allowed to discard
If there are 0 clue tokens, you are not allowed to give a clue
If nothing else applies and we cannot discard (8 clues), give a rank save clue:
  it must not leave a critical card on chop, should prefer not locking, and must not save trash.
-}
refSieveDecideMove :: Game RefSieve -> Move
refSieveDecideMove g@Game{..}
    | Just move <- maybeFillInClue = move
    | Just move <- maybePlay = move
    | Just move <- maybePlayClue = move
    | Just move <- maybeSaveClue = move
    | Just move <- maybeSafeDiscard = move
    | Just move <- maybeChopDiscard = move
    | Just move <- maybeForcedPlay = move
    | Just move <- maybeTempoClue = move
    | Just move <- maybeFallbackRankSave = move
    | Just move <- maybeDesperateRankSave = move
    | canClue =
        MoveClue{moveReceiverIndex = nextIdx, moveClue = RankClue lastCardRank}
    | otherwise = MoveDiscard{moveOrder = cardOrder (Seq.index ourHand (Seq.length ourHand - 1))}
  where
    playerCount = Seq.length gamePlayers
    ourIdx = gameOurPlayerIndex
    nextIdx = (ourIdx + 1) `mod` playerCount
    us = ourPlayer g
    ourHand = playerHand us
    ourStrat = playerStrategy us
    nextPlayer = Seq.index gamePlayers nextIdx
    nextHand = playerHand nextPlayer
    otherIndices = [(ourIdx + offset) `mod` playerCount | offset <- [1 .. playerCount - 1]]
    lastCardRank = fromMaybe 1 $ cardRank (Seq.index nextHand (Seq.length nextHand - 1))

    isActuallyPlayable card = case (cardSuitIndex card, cardRank card) of
        (Just suit, Just rank) -> Seq.index gamePlayStacks suit + 1 == rank
        _ -> False
    isActuallyTrash card = case (cardSuitIndex card, cardRank card) of
        (Just suit, Just rank) ->
            (rank <= Seq.index gamePlayStacks suit)
                || refSieveIsStranded g suit rank
        _ -> False
    -- Good Touch: trash is a duplicate of a played or Play Clued card.
    isGTPTrash card = case (cardSuitIndex card, cardRank card) of
        (Just suit, Just rank) ->
            rank <= Seq.index gamePlayStacks suit || isPlayCluedIdentity suit rank
        _ -> False
    isPlayCluedIdentity suit rank =
        any
            ( any
                ( \c ->
                    refSieveCardPlayable (cardStrategy c)
                        && cardSuitIndex c == Just suit
                        && cardRank c == Just rank
                )
                . playerHand
            )
            gamePlayers
    isActuallyCritical card = case (cardSuitIndex card, cardRank card) of
        (Just suit, Just rank) ->
            Seq.index gamePlayStacks suit < rank
                && refSieveDiscardedCount g suit rank == refSieveCopiesOfRank rank - 1
        _ -> False

    isOurPlayable card =
        refSieveCardPlayable (cardStrategy card)
            || refSieveIsKnownPlayable g card
    isSafeDiscardCard card =
        refSieveCardPTD (cardStrategy card)
            || refSieveIsKnownTrash g card

    nextChopSafe =
        case refSievePlayerChopIndex (playerStrategy nextPlayer) of
            Nothing -> True
            Just chopIdx ->
                let chopCard = Seq.index (playerHand nextPlayer) chopIdx
                 in isActuallyTrash chopCard || not (isActuallyCritical chopCard)
    nextAllowsPlay =
        refSievePlayerHasSafe (playerStrategy nextPlayer) || nextChopSafe

    canClue = gameClueTokens > 0
    canDiscard = gameClueTokens < 8

    -- Focus card for a play-clue target: unclued card to its right, wrapping.
    playFocusForTarget hand = refSieveUncluedRightOfWrap (refSieveUncluedIndexes hand)

    playClueTarget hand chopIndex color =
        let newlyTouched =
                refSieveNewlyTouchedIndexes
                    (\card -> cardSuitIndex card == Just color)
                    hand
            unclued = refSieveUncluedIndexes hand
         in refSievePlayTargetIndex
                unclued
                (refSievePlayFocusIndex chopIndex newlyTouched)

    colorWouldFillIn hand color =
        any
            ( \card ->
                refSieveCardClued (cardStrategy card)
                    && cardSuitIndex card == Just color
                    && ( knownWithPossibles [color] (cardPossibleRanks card) refSieveIsKnownPlayable
                            || knownWithPossibles [color] (cardPossibleRanks card) refSieveIsKnownTrash
                       )
            )
            hand
    rankWouldFillIn hand rank =
        any
            ( \card ->
                refSieveCardClued (cardStrategy card)
                    && cardRank card == Just rank
                    && ( knownWithPossibles (cardPossibleSuits card) [rank] refSieveIsKnownPlayable
                            || knownWithPossibles (cardPossibleSuits card) [rank] refSieveIsKnownTrash
                       )
            )
            hand
    knownWithPossibles suits ranks check =
        check
            g
            ( Card
                { cardSuitIndex = Nothing
                , cardRank = Nothing
                , cardOrder = 0
                , cardPossibleSuits = suits
                , cardPossibleRanks = ranks
                , cardStrategy = initCardInfo @RefSieve
                }
            )

    -- Rank is playable or already trash for every suit.
    isPlayableRank rank =
        and
            [ let top = Seq.index gamePlayStacks suit
               in rank <= top || top + 1 == rank
            | suit <- [0, 1, 2, 3, 4]
            ]

    discardClueTarget hand chopIndex rank
        | isPlayableRank rank = Nothing
        | rankWouldFillIn hand rank = Nothing
        | otherwise = do
            let newlyTouched =
                    refSieveNewlyTouchedIndexes
                        (\card -> cardRank card == Just rank)
                        hand
                unclued = refSieveUncluedIndexes hand
            focusIdx <- refSieveDiscardFocusIndex chopIndex unclued newlyTouched
            -- Just Nothing means Lock; Just (Just t) means chop moves to t
            pure (refSieveUncluedRightOf unclued focusIdx)

    maybeFillInClue
        | not canClue = Nothing
        | otherwise =
            listToMaybe $
                concatMap fillInCluesFor otherIndices
    fillInCluesFor receiverIdx =
        let hand = playerHand (Seq.index gamePlayers receiverIdx)
         in mapMaybe (fillInForCard receiverIdx) (toList hand)
    fillInForCard receiverIdx card
        | not (refSieveCardClued (cardStrategy card)) = Nothing
        | not (isActuallyTrash card) = Nothing
        | refSieveIsKnownTrash g card = Nothing
        | Just suit <- cardSuitIndex card
        , knownWithPossibles [suit] (cardPossibleRanks card) refSieveIsKnownTrash =
            Just MoveClue{moveReceiverIndex = receiverIdx, moveClue = ColorClue suit}
        | Just rank <- cardRank card
        , knownWithPossibles (cardPossibleSuits card) [rank] refSieveIsKnownTrash =
            Just MoveClue{moveReceiverIndex = receiverIdx, moveClue = RankClue rank}
        | otherwise = Nothing

    maybePlayClue
        | not canClue = Nothing
        | otherwise =
            listToMaybe $
                concatMap playCluesFor otherIndices
    playCluesFor receiverIdx =
        let player = Seq.index gamePlayers receiverIdx
            hand = playerHand player
            chopIndex = refSievePlayerChopIndex (playerStrategy player)
            idxs = [0 .. Seq.length hand - 1]
         in mapMaybe (playClueForCard receiverIdx hand chopIndex) idxs
    -- GTP is OK if every newly touched card is yet to be played, or will be known trash after the clue.
    newlyTouchedViolateGoodTouch targetCard willBeKnownTrash =
        any $ \c ->
            let isDupOfTarget =
                    cardOrder c /= cardOrder targetCard
                        && cardSuitIndex c == cardSuitIndex targetCard
                        && cardRank c == cardRank targetCard
                isBad = isGTPTrash c || isDupOfTarget
             in isBad && not (willBeKnownTrash c)
    colorViolatesGoodTouch hand color targetIdx =
        let targetCard = Seq.index hand targetIdx
            newlyTouched =
                [ c
                | c <- toList hand
                , not (refSieveCardClued (cardStrategy c))
                , cardSuitIndex c == Just color
                ]
            willBeKnownTrash c =
                knownWithPossibles [color] (cardPossibleRanks c) refSieveIsKnownTrash
         in newlyTouchedViolateGoodTouch targetCard willBeKnownTrash newlyTouched
    rankViolatesGoodTouch hand rank targetIdx =
        let targetCard = Seq.index hand targetIdx
            newlyTouched =
                [ c
                | c <- toList hand
                , not (refSieveCardClued (cardStrategy c))
                , cardRank c == Just rank
                ]
            willBeKnownTrash c =
                knownWithPossibles (cardPossibleSuits c) [rank] refSieveIsKnownTrash
         in newlyTouchedViolateGoodTouch targetCard willBeKnownTrash newlyTouched
    playClueForCard receiverIdx hand chopIndex targetIdx =
        let card = Seq.index hand targetIdx
         in if not (isActuallyPlayable card)
                || refSieveIsKnownPlayable g card
                || refSieveCardPlayable (cardStrategy card)
                || isGTPTrash card
                then Nothing
                else do
                    focusIdx <- playFocusForTarget hand targetIdx
                    color <- cardSuitIndex (Seq.index hand focusIdx)
                    if colorWouldFillIn hand color || colorViolatesGoodTouch hand color targetIdx
                        then Nothing
                        else case playClueTarget hand chopIndex color of
                            Just target
                                | target == targetIdx ->
                                    Just MoveClue{moveReceiverIndex = receiverIdx, moveClue = ColorClue color}
                            _ -> Nothing

    maybeSaveClue
        | not canClue = Nothing
        | otherwise =
            listToMaybe $
                mapMaybe saveClueFor otherIndices
    saveClueFor receiverIdx =
        let player = Seq.index gamePlayers receiverIdx
            hand = playerHand player
            strat = playerStrategy player
            chopIndex = refSievePlayerChopIndex strat
         in do
                chopIdx <- chopIndex
                let chopCard = Seq.index hand chopIdx
                if not (isActuallyCritical chopCard)
                    || refSievePlayerHasSafe strat
                    then Nothing
                    else
                        listToMaybe
                            [ MoveClue{moveReceiverIndex = receiverIdx, moveClue = RankClue rank}
                            | rank <- [1, 2, 3, 4, 5]
                            , Just _ <- [discardClueTarget hand chopIndex rank]
                            ]

    maybePlay =
        let playable = Seq.filter isOurPlayable ourHand
         in if not (null playable) && nextAllowsPlay
                then Just MovePlay{moveOrder = cardOrder (Seq.index playable 0)}
                else Nothing

    maybeSafeDiscard
        | not canDiscard = Nothing
        | otherwise =
            case Seq.findIndexL isSafeDiscardCard ourHand of
                Just idx -> Just MoveDiscard{moveOrder = cardOrder (Seq.index ourHand idx)}
                Nothing -> Nothing

    maybeChopDiscard
        | not canDiscard = Nothing
        | refSieveHasSafeAction g ourHand = Nothing
        | Just chopIdx <- refSievePlayerChopIndex ourStrat =
            Just MoveDiscard{moveOrder = cardOrder (Seq.index ourHand chopIdx)}
        | otherwise = Nothing

    maybeForcedPlay =
        let playable = Seq.filter isOurPlayable ourHand
         in if null playable
                then Nothing
                else Just MovePlay{moveOrder = cardOrder (Seq.index playable 0)}

    maybeTempoClue
        | not canClue = Nothing
        | otherwise =
            listToMaybe $
                concatMap tempoCluesFor otherIndices
    tempoCluesFor receiverIdx =
        let hand = playerHand (Seq.index gamePlayers receiverIdx)
            idxs = [0 .. Seq.length hand - 1]
         in mapMaybe (tempoClueForCard receiverIdx hand) idxs
    -- Fill in an already-clued playable card so it becomes known playable (sooner play).
    tempoClueForCard receiverIdx hand targetIdx =
        let card = Seq.index hand targetIdx
         in if not (refSieveCardClued (cardStrategy card))
                || not (isActuallyPlayable card)
                || refSieveIsKnownPlayable g card
                || isGTPTrash card
                then Nothing
                else case (cardSuitIndex card, cardRank card) of
                    (Just suit, Just rank)
                        | length (cardPossibleSuits card) > 1
                            && not (colorViolatesGoodTouch hand suit targetIdx) ->
                            Just MoveClue{moveReceiverIndex = receiverIdx, moveClue = ColorClue suit}
                        | length (cardPossibleRanks card) > 1
                            && not (rankViolatesGoodTouch hand rank targetIdx) ->
                            Just MoveClue{moveReceiverIndex = receiverIdx, moveClue = RankClue rank}
                        | otherwise -> Nothing
                    _ -> Nothing

    -- Stall / 8-clue fallback: rank discard clue that saves non-trash without
    -- putting critical on the new chop. Prefer a real chop move over Lock.
    maybeFallbackRankSave
        | canDiscard = Nothing
        | not canClue = Nothing
        | otherwise =
            listToMaybe (rankSaves False False ++ rankSaves True False)
    -- Last resort at 8 clues: still never put critical on chop, but may save trash.
    maybeDesperateRankSave
        | not canClue = Nothing
        | otherwise =
            listToMaybe (rankSaves False True ++ rankSaves True True)
    rankSaves allowLock allowSaveTrash =
        concatMap (rankSavesFor allowLock allowSaveTrash) otherIndices
    rankSavesFor allowLock allowSaveTrash receiverIdx =
        let player = Seq.index gamePlayers receiverIdx
            hand = playerHand player
            chopIndex = refSievePlayerChopIndex (playerStrategy player)
         in case chopIndex of
                Nothing -> []
                Just chopIdx ->
                    let oldChopCard = Seq.index hand chopIdx
                     in if not allowSaveTrash && isActuallyTrash oldChopCard
                            then []
                            else
                                [ MoveClue{moveReceiverIndex = receiverIdx, moveClue = RankClue rank}
                                | rank <- [1, 2, 3, 4, 5]
                                , Just newChop <- [discardClueTarget hand chopIndex rank]
                                , case newChop of
                                    Nothing -> allowLock
                                    Just targetIdx ->
                                        not allowLock
                                            && targetIdx > chopIdx
                                            && not (isActuallyCritical (Seq.index hand targetIdx))
                                ]

data RefSieve

instance Strategy RefSieve where
    type CardInfo RefSieve = RefSieveCard
    type PlayerInfo RefSieve = RefSievePlayer
    type GameInfo RefSieve = RefSieveGame
    initCardInfo =
        RefSieveCard
            { refSieveCardClued = False
            , refSieveCardPTD = False
            , refSieveCardPlayable = False
            }
    initPlayerInfo =
        RefSievePlayer
            { refSievePlayerChopIndex = Just 0
            , refSievePlayerCluedSince = False
            , refSievePlayerHasSafe = False
            }
    initGameInfo = RefSieveGame{}
    interpretClue = refSieveInterpretClue
    interpretDiscard = refSieveInterpretDiscard
    interpretPlay = refSieveInterpretPlay
    interpretMisplay = refSieveInterpretMisplay
    interpretDraw = refSieveInterpretDraw
    interpretTurn = refSieveInterpretTurn
    decideMove = refSieveDecideMove
