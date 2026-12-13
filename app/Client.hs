{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

{- | The WebSocket connection: receive loop, message dispatch, and reply
routing. Lobby, chat, and game handling live in `Client.Lobby`,
`Client.Chat`, and `Client.Fold`.
-}
module Client (client) where

import Client.Chat (handleChat)
import Client.Lobby
import Client.Records
import Client.State

import Control.Exception (try)
import Control.Monad (forever, guard)
import Data.Aeson
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Lazy qualified as BL
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Network.WebSockets qualified as WS
import System.Log.Logger

prettyValue :: Value -> String
prettyValue = TL.unpack . TLE.decodeUtf8 . encodePretty

handleMessage :: Client -> Value -> IO ()
handleMessage c@Client{..} (Object obj)
    | Just ev <- KM.lookup "event" obj = handleEvent c ev data'
    | Just rep <- KM.lookup "reply" obj = handleReply c rep data' error'
    | otherwise = logL clientLogger WARNING "Message has neither an \"event\" nor a \"reply\" key."
  where
    data' = KM.lookup "data" obj
    error' = KM.lookup "error" obj
handleMessage Client{..} _ = logL clientLogger WARNING "Message was not a JSON object."

handleEvent :: Client -> Value -> Maybe Value -> IO ()
handleEvent Client{..} ev Nothing =
    logL clientLogger WARNING ("No data received with event: " ++ show ev ++ ".")
handleEvent c@Client{..} ev (Just data') = do
    logL clientLogger INFO ("Received event: " ++ show ev ++ ".")
    onEvent c ev data'

onEvent :: Client -> Value -> Value -> IO ()
onEvent c@Client{..} "chat" data' =
    case fromJSON data' of
        Success (d :: Chat) -> handleChat c d
        Error err -> logL clientLogger WARNING ("Bad chat data: " ++ err)
onEvent c@Client{..} "welcome" data' =
    case fromJSON data' of
        Success (d :: Welcome) -> handleWelcome c d
        Error err -> logL clientLogger WARNING ("Bad welcome data: " ++ err)
onEvent c@Client{..} "table" data' =
    case fromJSON data' of
        Success (d :: Table) -> handleTable c d
        Error err -> logL clientLogger WARNING ("Bad table data: " ++ err)
onEvent c@Client{..} "tableRemoved" data' =
    case fromJSON data' of
        Success (d :: TableRemoved) -> handleTableRemoved c d
        Error err -> logL clientLogger WARNING ("Bad tableRemoved data: " ++ err)
onEvent c@Client{..} "tableJoined" data' =
    case fromJSON data' of
        Success (d :: TableJoined) -> handleTableJoined c d
        Error err -> logL clientLogger WARNING ("Bad tableJoined data: " ++ err)
onEvent c@Client{..} "gameState" data' =
    case fromJSON data' of
        Success (d :: GameState) -> handleGameState c d
        Error err -> logL clientLogger WARNING ("Bad gameState data: " ++ err)
onEvent c@Client{..} "gameEvent" data' =
    case fromJSON data' of
        Success (d :: GameState) -> handleGameState c d
        Error err -> logL clientLogger WARNING ("Bad gameEvent data: " ++ err)
onEvent c@Client{..} "gameFinished" data' =
    case fromJSON data' of
        Success (d :: GameFinished) -> handleGameFinished c d
        Error err -> logL clientLogger WARNING ("Bad gameFinished data: " ++ err)
-- onEvent c@Client{..} "warning" data'
-- onEvent c@Client{..} "error" data'
onEvent Client{..} ev _ = logL clientLogger DEBUG ("Ignoring unhandled event: " ++ show ev ++ ".")

handleReply :: Client -> Value -> Maybe Value -> Maybe Value -> IO ()
handleReply c@Client{..} rep data' error' =
    case fromJSON rep of
        Success (reqID :: Int) -> onReply c reqID data' error'
        Error err -> logL clientLogger WARNING ("Reply field is not a request ID: " ++ show err)

onReply :: Client -> Int -> Maybe Value -> Maybe Value -> IO ()
onReply Client{..} reqID _ (Just err) =
    logL clientLogger WARNING ("Request " ++ show reqID ++ " failed: " ++ show err)
onReply Client{..} reqID data' _ = do
    handler <- atomicModifyIORef' clientPending (\m -> (Map.delete reqID m, Map.lookup reqID m))
    case handler of
        Nothing -> logL clientLogger WARNING ("Received reply for unknown request " ++ show reqID)
        Just f -> f data'

parseWelcome :: Value -> Maybe Welcome
parseWelcome = parseMaybe $ withObject "message" $ \o -> do
    ev <- o .: "event"
    guard (ev == ("welcome" :: TL.Text))
    o .: "data"

awaitWelcome :: Logger -> WS.Connection -> IO Welcome
awaitWelcome logger conn = do
    msg <- WS.receiveData conn :: IO BL.ByteString
    case eitherDecode msg :: Either String Value of
        Left err -> do
            logL logger WARNING ("Could not decode message: " ++ err)
            awaitWelcome logger conn
        Right v -> do
            logL logger DEBUG ("Received message:\n" ++ prettyValue v)
            case parseWelcome v of
                Just welcome -> pure welcome
                Nothing -> do
                    logL logger WARNING "Expected a welcome message, waiting for the next one."
                    awaitWelcome logger conn

client :: WS.ClientApp ()
client conn = do
    logger <- getLogger "hanab-bot.client"
    logL logger INFO "Successfully connected to server."

    welcome <- awaitWelcome logger conn

    reqID <- newIORef 1
    tables <- newIORef (Map.fromList [(tableID t, t) | t <- welcomeTables welcome])
    pending <- newIORef Map.empty
    games <- newIORef Map.empty
    pendingMoves <- newIORef Set.empty

    let c =
            Client
                { clientLogger = logger
                , clientConn = conn
                , clientReqID = reqID
                , clientUsername = welcomeUsername welcome
                , clientTables = tables
                , clientPending = pending
                , clientGames = games
                , clientPendingMoves = pendingMoves
                }

    logL logger INFO "Received welcome message"
    mapM_
        (\tableID -> send c "tableReattend" (object ["tableId" .= tableID]))
        (welcomePlayingAtTables welcome)

    r <-
        try
            ( forever $ do
                msg <- WS.receiveData conn :: IO BL.ByteString
                case eitherDecode msg :: Either String Value of
                    Left err -> logL logger WARNING ("Could not decode message: " ++ err)
                    Right v -> do
                        logL logger DEBUG ("Received message:\n" ++ prettyValue v)
                        handleMessage c v
            )
    case r of
        Left (e :: WS.ConnectionException) -> logL logger INFO ("Connection closed: " ++ show e)
        Right () -> pure ()
