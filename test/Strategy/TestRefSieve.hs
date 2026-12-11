module Strategy.TestRefSieve (tests) where

import Client.Fold (applyGameEvent)
import Data.Sequence qualified as Seq
import Game (
    CardIdentity (..),
    Clue (..),
    ClueEvent (..),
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
import Strategy.RefSieve (RefSieve, RefSievePlayer (..))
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
            , -- Bo1
              DrawEvent (Just $ CardIdentity 1 0) 5 1
            , DrawEvent (Just $ CardIdentity 2 2) 6 1
            , DrawEvent (Just $ CardIdentity 1 3) 7 1
            , DrawEvent (Just $ CardIdentity 3 0) 8 1
            , DrawEvent (Just $ CardIdentity 3 4) 9 1
            , -- Carol
              DrawEvent (Just $ CardIdentity 2 0) 10 2
            , DrawEvent (Just $ CardIdentity 4 1) 11 2
            , DrawEvent (Just $ CardIdentity 1 1) 12 2
            , DrawEvent (Just $ CardIdentity 4 2) 13 2
            , DrawEvent (Just $ CardIdentity 5 2) 14 2
            ]

isCardIdentity :: forall s. (Bot s) => CardIdentity -> Card s -> Bool
isCardIdentity identity card =
    Just (cardIdentitySuitIndex identity) == cardSuitIndex card
        && Just (cardIdentityRank identity) == cardRank card

getPlayer :: forall s. (Bot s) => Game s -> Int -> Player s
getPlayer game = Seq.index (gamePlayers game)

getPlayerCard :: forall s. (Bot s) => Int -> Int -> Game s -> Card s
getPlayerCard playerIndex cardIndex game =
    let player = getPlayer game playerIndex
     in Seq.index (playerHand player) cardIndex

applyEvents :: forall s. (Bot s) => Game s -> [GameEvent] -> Game s
applyEvents = foldl' (\acc -> fst . applyGameEvent acc)

tests :: TestTree
tests =
    testGroup
        "Strategy.RefSieve"
        [ testCase "Right-most card is first drawn"
            $ assertBool
                "Expected Bob's right most card to be his first drawn"
            $ isCardIdentity (CardIdentity 1 0) (getPlayerCard 1 4 threePlayerGame)
        , testCase "Giving a lock clue sets player's chopIndex to Nothing" $
            refSievePlayerChopIndex
                ( playerStrategy $
                    getPlayer
                        ( applyEvents
                            threePlayerGame
                            [Clue $ ClueEvent (RankClue 2) [10] 0 2]
                        )
                        2
                )
                @?= Nothing
        , testCase "A rank clue that touches no new cards doesn't move chop" $
            refSievePlayerChopIndex
                ( playerStrategy $
                    getPlayer
                        ( applyEvents
                            threePlayerGame
                            [ Clue $ ClueEvent (ColorClue 1) [11, 12] 0 2
                            , Clue $ ClueEvent (RankClue 1) [12] 1 2
                            ]
                        )
                        2
                )
                @?= Just 0
        , testCase "A color clue that touches the chop moves the chop to the next unclued card" $
            refSievePlayerChopIndex
                ( playerStrategy $
                    getPlayer
                        ( applyEvents
                            threePlayerGame
                            [Clue $ ClueEvent (ColorClue 2) [13, 14] 0 2]
                        )
                        2
                )
                @?= Just 2
        ]
