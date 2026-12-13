{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Client.Lobby (
    handleWelcome,
    handleTable,
    handleTableRemoved,
    handleTableJoined,
    handleGameInit,
    handleGameState,
    handleGameFinished,
    getGame,
    leaveIfAlone,
) where

import Client.Fold (applyGameEvent)
import Client.Records
import Client.State
import GameEvents (CardNote (..), formatNote)
import Strategy
import Strategy.RefSieve (RefSieve)

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, finally, try)
import Control.Monad (unless, void)
import Data.Aeson
import Data.Foldable (foldlM)
import Data.IORef (atomicModifyIORef', modifyIORef', readIORef)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text.Lazy qualified as TL
import System.Log.Logger
import Text.Pretty.Simple (pShow)

handleWelcome :: Client -> Welcome -> IO ()
handleWelcome Client{..} wel = logL clientLogger WARNING ("Received another welcome payload: " ++ show wel)

handleTable :: Client -> Table -> IO ()
handleTable c d = do
    leaveIfAlone c d
    modifyIORef' (clientTables c) (Map.insert (tableID d) d)

handleTableRemoved :: Client -> TableRemoved -> IO ()
handleTableRemoved c = modifyIORef' (clientTables c) . Map.delete . tableRemovedTableId

leaveIfAlone :: Client -> Table -> IO ()
leaveIfAlone c@Client{..} Table{..}
    | tablePlayerNames == [clientUsername] =
        send c "tableLeave" (object ["tableId" .= tableID])
    | otherwise = pure ()

handleTableJoined :: Client -> TableJoined -> IO ()
handleTableJoined c TableJoined{tableJoinedStage = "replay", ..} =
    send c "tableUnattend" (object ["tableId" .= tableJoinedTableId])
handleTableJoined c TableJoined{..}
    | tableJoinedStage == "justStarted" || tableJoinedStage == "playing" =
        sendWithCallback c "gameInitLoad" (object ["tableId" .= tableJoinedTableId]) (handleGameInit tableJoinedTableId)
    | otherwise = pure ()

handleGameInit :: Int -> Client -> Maybe Value -> IO ()
handleGameInit tableID c@Client{..} (Just data') =
    case fromJSON data' of
        Success (d :: GameInit) -> do
            let game = initGame tableID (gameInitPlayerNames d) (gameInitOurPlayerIndex d) :: Game RefSieve
            atomicModifyIORef' clientGames (\m -> (Map.insert tableID (StrategyGame game) m, ()))
            logL clientLogger INFO ("Received game: " ++ show game)
            send c "gameStateLoad" (object ["tableId" .= tableID])
        Error err -> logL clientLogger WARNING ("Bad gameInit data: " ++ err)
handleGameInit _ _ _ = pure ()

getGame :: Client -> Int -> IO (Maybe StrategyGame)
getGame Client{..} tableID = Map.lookup tableID <$> readIORef clientGames

sendCardNote :: Client -> Int -> Map.Map Int CardNote -> (Int, CardNote) -> IO ()
sendCardNote c tableId existingNotes (order, note) =
    send
        c
        "note"
        ( object
            [ "tableId" .= tableId
            , "order" .= order
            , "text"
                .= case Map.lookup order existingNotes of
                    Nothing -> formatNote note
                    Just (CardNote _ oldText) -> oldText ++ "|" ++ formatNote note
            ]
        )

handleGameState :: Client -> GameState -> IO ()
handleGameState c@Client{..} GameState{..} = do
    mSGame <- getGame c gameStateTableId
    case mSGame of
        Nothing -> logL clientLogger WARNING ("Received gameState for an unknown game: " ++ show gameStateTableId)
        Just (StrategyGame game) -> do
            (game', warnings) <-
                foldlM
                    ( \(g, ws) event -> do
                        let (g', w) = applyGameEvent g event
                        mapM_
                            (sendCardNote c gameStateTableId (gameNotes g'))
                            (Map.toList (gameNewNotes g'))
                        pure (g', ws ++ w)
                    )
                    (game, [])
                    gameStateEvents
            mapM_ (logL clientLogger WARNING) warnings
            atomicModifyIORef' clientGames (\m -> (Map.insert gameStateTableId (StrategyGame game') m, ()))
            logL
                clientLogger
                DEBUG
                ("Game state at table " ++ show gameStateTableId ++ ": " ++ TL.unpack (pShow game'))
            send c "gameLoaded" (object ["tableId" .= gameStateTableId])
            case gameCurrentPlayerIndex game' == gameOurPlayerIndex game' of
                True -> scheduleMove c gameStateTableId
                False -> pure ()

{- | Wait 3 seconds for this table only, then send a move if it is still ours.
Other tables keep receiving and acting while this delay runs.
-}
scheduleMove :: Client -> Int -> IO ()
scheduleMove c@Client{..} tableId = do
    alreadyPending <-
        atomicModifyIORef' clientPendingMoves $ \pending ->
            if Set.member tableId pending
                then (pending, True)
                else (Set.insert tableId pending, False)
    unless alreadyPending $
        void $
            forkIO $
                finally
                    ( do
                        threadDelay 3000000
                        result <- try sendPendingMove
                        case result of
                            Left (e :: SomeException) ->
                                logL clientLogger WARNING ("Delayed move for table " ++ show tableId ++ " failed: " ++ show e)
                            Right () -> pure ()
                    )
                    ( atomicModifyIORef' clientPendingMoves $ \pending ->
                        (Set.delete tableId pending, ())
                    )
  where
    sendPendingMove = do
        mSGame <- getGame c tableId
        case mSGame of
            Just (StrategyGame game)
                | gameCurrentPlayerIndex game == gameOurPlayerIndex game ->
                    send
                        c
                        "playerAction"
                        ( object
                            [ "tableId" .= tableId
                            , "action" .= toJSON (decideMove game)
                            ]
                        )
            _ -> pure ()

handleGameFinished :: Client -> GameFinished -> IO ()
handleGameFinished c@Client{..} GameFinished{..} = do
    send c "tableUnattend" (object ["tableId" .= gameFinishedTableId])
    atomicModifyIORef' clientGames (\m -> (Map.delete gameFinishedTableId m, ()))
