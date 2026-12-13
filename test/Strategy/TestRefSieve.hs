module Strategy.TestRefSieve (tests) where

import Client.Fold (applyGameEvent)
import Data.Foldable (Foldable (toList))
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import GameEvents (
    CardIdentity (..),
    CardNote (..),
    Clue (..),
    ClueEvent (..),
    DiscardEvent (..),
    DrawEvent (..),
    GameEvent (..),
 )
import Strategy (
    Bot,
    Card (..),
    Game (..),
    Player (..),
    initGame,
 )
import Strategy.RefSieve (
    RefSieve,
    RefSieveCard (..),
    RefSievePlayer (..),
 )
import Test.Tasty
import Test.Tasty.HUnit

threePlayerGame :: Game RefSieve
threePlayerGame = foldl' (\acc -> fst . applyGameEvent acc) initialGame initialDeal
  where
    initialGame = initGame @RefSieve 0 ["alice", "bob", "carol"] 0
    -- DrawEvent{drawEventIdentity, drawEventOrder, drawEventPlayerIndex}
    -- CardIdentity{cardIdentityRank, cardIdentitySuitIndex}
    initialDeal =
        map
            Draw
            [ -- Alice
              DrawEvent Nothing 0 0
            , DrawEvent Nothing 1 0
            , DrawEvent Nothing 2 0
            , DrawEvent Nothing 3 0
            , DrawEvent Nothing 4 0
            , -- Bob
              DrawEvent (Just $ CardIdentity 1 0) 5 1
            , DrawEvent (Just $ CardIdentity 1 2) 6 1
            , DrawEvent (Just $ CardIdentity 3 3) 7 1
            , DrawEvent (Just $ CardIdentity 3 0) 8 1
            , DrawEvent (Just $ CardIdentity 2 4) 9 1
            , -- Carol
              DrawEvent (Just $ CardIdentity 2 0) 10 2
            , DrawEvent (Just $ CardIdentity 4 1) 11 2
            , DrawEvent (Just $ CardIdentity 1 1) 12 2
            , DrawEvent (Just $ CardIdentity 4 2) 13 2
            , DrawEvent (Just $ CardIdentity 5 2) 14 2
            ]

-- | isCardIdentity identity card
isCardIdentity :: forall s. (Bot s) => CardIdentity -> Card s -> Bool
isCardIdentity identity card =
    Just (cardIdentitySuitIndex identity) == cardSuitIndex card
        && Just (cardIdentityRank identity) == cardRank card

-- | getPlayer game playerIndex
getPlayer :: forall s. (Bot s) => Game s -> Int -> Player s
getPlayer game = Seq.index (gamePlayers game)

-- | getPlayerCard game playerIndex cardIndex
getPlayerCard :: forall s. (Bot s) => Game s -> Int -> Int -> Card s
getPlayerCard game playerIndex cardIndex =
    let player = getPlayer game playerIndex
     in Seq.index (playerHand player) cardIndex

-- | getPlayerChopIndex game playerIndex
getPlayerChopIndex :: Game RefSieve -> Int -> Maybe Int
getPlayerChopIndex game = refSievePlayerChopIndex . playerStrategy . getPlayer game

-- | getPlayableCardIndexes game playerIndex
getPlayableCardIndexes :: Game RefSieve -> Int -> [Int]
getPlayableCardIndexes game playerIndex =
    let hand = playerHand $ getPlayer game playerIndex
        playable =
            Seq.filter
                (refSieveCardPlayable . cardStrategy . snd)
                (Seq.zip (Seq.fromList [0 .. Seq.length hand - 1]) hand)
     in map fst (toList playable)

-- | applyEvents game events
applyEvents :: forall s. (Bot s) => Game s -> [GameEvent] -> Game s
applyEvents = foldl' (\acc -> fst . applyGameEvent acc)

-- | setCardsClued game playerIndex orders
setCardsClued :: Game RefSieve -> Int -> [Int] -> Game RefSieve
setCardsClued game playerIndex orders =
    let player = getPlayer game playerIndex
        updateCard card
            | cardOrder card `elem` orders =
                card{cardStrategy = (cardStrategy card){refSieveCardClued = True}}
            | otherwise = card
        newHand = fmap updateCard (playerHand player)
        newPlayers = Seq.update playerIndex player{playerHand = newHand} (gamePlayers game)
     in game{gamePlayers = newPlayers}

-- | setStacks game stacks
setStacks :: forall s. (Bot s) => Game s -> [Int] -> Game s
setStacks game stacks = game{gamePlayStacks = Seq.fromList stacks}

rankClueTests :: TestTree
rankClueTests =
    testGroup
        "Strategy.RefSieve.RankClue"
        [ testCase "Giving a lock clue sets player's chopIndex to Nothing" $
            getPlayerChopIndex
                ( applyEvents
                    threePlayerGame
                    [Clue $ ClueEvent (RankClue 2) [10] 0 2]
                )
                2
                @?= Nothing
        , testCase "A rank clue that touches no new cards doesn't move chop" $
            getPlayerChopIndex
                ( applyEvents
                    (setCardsClued threePlayerGame 2 [11, 12])
                    [Clue $ ClueEvent (RankClue 1) [12] 0 2]
                )
                2
                @?= Just 0
        , testCase "A rank clue that touches adjacent cards moves chop to next unclued card" $
            getPlayerChopIndex
                ( applyEvents
                    threePlayerGame
                    [Clue $ ClueEvent (RankClue 3) [7, 8] 0 1]
                )
                1
                @?= Just 3
        , testCase "A rank clue that touches non-adjacent cards moves chop to first unclued card right of a clued card" $
            getPlayerChopIndex
                ( applyEvents
                    threePlayerGame
                    [Clue $ ClueEvent (RankClue 4) [11, 13] 0 2]
                )
                2
                @?= Just 2
        , testCase "A rank clue that touches only one new card still moves chop" $
            getPlayerChopIndex
                ( applyEvents
                    (setCardsClued threePlayerGame 2 [11, 12])
                    [Clue $ ClueEvent (RankClue 4) [11, 13] 0 2]
                )
                2
                @?= Just 4
        , testCase "A rank clue that touches playable numbers doesn't move chop" $
            getPlayerChopIndex
                ( applyEvents
                    threePlayerGame
                    [Clue $ ClueEvent (RankClue 1) [5, 6] 0 1]
                )
                1
                @?= Just 0
        , testCase "A rank clue locks a hand when cluing the last unclued card" $
            getPlayerChopIndex
                ( applyEvents
                    (setCardsClued threePlayerGame 1 [5, 6])
                    [Clue $ ClueEvent (RankClue 3) [7, 8] 0 1]
                )
                1
                @?= Nothing
        , testCase "A rank clue does not lock a hand on a reclue" $
            getPlayerChopIndex
                ( applyEvents
                    (setCardsClued threePlayerGame 1 [5, 6, 7, 8])
                    [Clue $ ClueEvent (RankClue 1) [5, 6] 0 1]
                )
                1
                @?= Just 0
        ]

colorClueTests :: TestTree
colorClueTests =
    testGroup
        "Strategy.RefSieve.ColorClue"
        [ testCase "A color clue that touches the chop moves the chop to the next unclued card" $
            getPlayerChopIndex
                ( applyEvents
                    threePlayerGame
                    [Clue $ ClueEvent (ColorClue 2) [13, 14] 0 2]
                )
                2
                @?= Just 2
        , testCase "A color clue that touches slot 1 wraps around to target slot n" $
            getPlayableCardIndexes
                ( applyEvents
                    threePlayerGame
                    [Clue $ ClueEvent (ColorClue 4) [9] 0 1]
                )
                1
                @?= [4]
        , testCase "A color clue that touches slots 1 and 2 targets slot 1" $
            getPlayableCardIndexes
                ( applyEvents
                    threePlayerGame
                    [Clue $ ClueEvent (ColorClue 2) [13, 14] 0 2]
                )
                2
                @?= [0]
        , testCase "A color clue that touches non-adjacent slots targets left most" $
            getPlayableCardIndexes
                ( applyEvents
                    threePlayerGame
                    [Clue $ ClueEvent (ColorClue 0) [5, 8] 0 1]
                )
                1
                @?= [0]
        ]

noteTests :: TestTree
noteTests =
    testGroup
        "Strategy.RefSieve.Notes"
        [ testCase "known trash from color clue gets a [kt] note" $
            Map.filter
                (== "[kt]")
                ( Map.map
                    cardNoteText
                    ( gameNewNotes
                        ( applyEvents
                            (setStacks threePlayerGame [5, 0, 0, 0, 0])
                            [Clue $ ClueEvent (ColorClue 0) [5, 8] 0 1]
                        )
                    )
                )
                @?= Map.fromList [(5, "[kt]"), (8, "[kt]")]
        , testCase "discarding the last copies of a lower rank notes stranded higher cards as [kt]" $
            Map.filter
                (== "[kt]")
                ( Map.map
                    cardNoteText
                    ( gameNewNotes
                        ( applyEvents
                            knownRedFour
                            [Discard $ DiscardEvent (CardIdentity 3 0) 11 2]
                        )
                    )
                )
                @?= Map.fromList [(5, "[kt]")]
        ]
  where
    knownRedFour =
        applyEvents
            (initGame @RefSieve 0 ["alice", "bob", "carol"] 0)
            ( map
                Draw
                [ DrawEvent Nothing 0 0
                , DrawEvent Nothing 1 0
                , DrawEvent Nothing 2 0
                , DrawEvent Nothing 3 0
                , DrawEvent Nothing 4 0
                , DrawEvent (Just $ CardIdentity 4 0) 5 1
                , DrawEvent (Just $ CardIdentity 1 1) 6 1
                , DrawEvent (Just $ CardIdentity 1 2) 7 1
                , DrawEvent (Just $ CardIdentity 1 3) 8 1
                , DrawEvent (Just $ CardIdentity 1 4) 9 1
                , DrawEvent (Just $ CardIdentity 3 0) 10 2
                , DrawEvent (Just $ CardIdentity 3 0) 11 2
                , DrawEvent (Just $ CardIdentity 2 1) 12 2
                , DrawEvent (Just $ CardIdentity 2 2) 13 2
                , DrawEvent (Just $ CardIdentity 2 3) 14 2
                ]
                ++ [ Clue $ ClueEvent (ColorClue 0) [5] 0 1
                   , Clue $ ClueEvent (RankClue 4) [5] 0 1
                   , Discard $ DiscardEvent (CardIdentity 3 0) 10 2
                   ]
            )

tests :: TestTree
tests =
    testGroup
        "Strategy.RefSieve"
        [ testCase "Right-most card is first drawn"
            $ assertBool
                "Expected right most card to be first drawn card"
            $ isCardIdentity (CardIdentity 1 0) (getPlayerCard threePlayerGame 1 4)
        , rankClueTests
        , colorClueTests
        , noteTests
        ]
