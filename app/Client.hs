{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Client (client, module Client.Records) where

import Client.Records

import Control.Exception (try)
import Control.Monad (forever, guard)
import Data.Aeson
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Network.WebSockets qualified as WS
import System.Log.Logger

data Client = Client
    { clientLogger :: Logger
    , clientConn :: WS.Connection
    , clientReqID :: IORef Int
    , clientUsername :: String
    , clientTables :: IORef (Map Int Table)
    }

prettyValue :: Value -> String
prettyValue = TL.unpack . TLE.decodeUtf8 . encodePretty

handleMessage :: Client -> Value -> IO ()
handleMessage c@Client{..} (Object obj)
    | Just ev <- KM.lookup "event" obj = handleEvent c ev data'
    | Just rep <- KM.lookup "reply" obj = handleReply clientLogger rep data' error'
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
        Error err -> logL clientLogger WARNING ("Bad chat payload: " ++ err)
onEvent c@Client{..} "welcome" data' =
    case fromJSON data' of
        Success (d :: Welcome) -> handleWelcome c d
        Error err -> logL clientLogger WARNING ("Bad welcome payload: " ++ err)
onEvent c@Client{..} "table" data' =
    case fromJSON data' of
        Success (d :: Table) -> do
            leaveIfAlone c d
            modifyIORef' clientTables (Map.insert (tableID d) d)
        Error err -> logL clientLogger WARNING ("Bad welcome payload: " ++ err)
onEvent Client{..} "tableRemoved" data' =
    case fromJSON data' of
        Success (d :: TableRemoved) -> modifyIORef' clientTables (Map.delete (tableRemovedID d))
        Error err -> logL clientLogger WARNING ("Bad welcome payload: " ++ err)
-- onEvent c@Client{..} "warning" data'
-- onEvent c@Client{..} "error" data'
-- onEvent c@Client{..} "tableJoined" data'
onEvent Client{..} ev _ = logL clientLogger DEBUG ("Ignoring unhandled event: " ++ show ev ++ ".")

handleChat :: Client -> Chat -> IO ()
handleChat
    c@Client{..}
    Chat
        { chatAuthorType = "user"
        , chatType = "private"
        , chatText = '/' : command
        , ..
        }
        | chatRecipient == clientUsername = onChatCommand c command chatAuthor
handleChat _ _ = pure ()

onChatCommand :: Client -> String -> String -> IO ()
onChatCommand c@Client{..} "join" from = do
    tableMap <- readIORef clientTables
    joinTable
        c
        from
        $ listToMaybe
        $ Map.elems
        $ Map.filter
            (\Table{..} -> tablePhase == "pregame" && tableOwner == from)
            tableMap
onChatCommand c command from = privateMessage c from ("Unknown command: " ++ command ++ ".")

privateMessage :: Client -> String -> String -> IO ()
privateMessage c recipient message =
    send
        c
        "chatPm"
        ( object
            [ "text" .= message
            , "recipient" .= recipient
            ]
        )

joinTable :: Client -> String -> Maybe Table -> IO ()
joinTable c recipient Nothing = privateMessage c recipient "You are not the owner of any tables."
joinTable c recipient (Just Table{..})
    | length tablePlayerNames >= tableMaxPlayers = privateMessage c recipient "Your table is full."
    | otherwise = send c "tableJoin" (object ["tableId" .= tableID])

leaveIfAlone :: Client -> Table -> IO ()
leaveIfAlone c@Client{..} Table{..}
    | tablePlayerNames == [clientUsername] =
        send c "tableLeave" (object ["tableId" .= tableID])
    | otherwise = pure ()

handleReply :: Logger -> Value -> Maybe Value -> Maybe Value -> IO ()
handleReply logger rep _data' _error' = logL logger INFO ("Got reply: " ++ show rep)

handleWelcome :: Client -> Welcome -> IO ()
handleWelcome Client{..} wel = logL clientLogger INFO (show wel)

send :: Client -> String -> Value -> IO ()
send Client{..} request data' = do
    n <- atomicModifyIORef' clientReqID (\i -> (i + 1, i))
    WS.sendTextData clientConn $
        encode
            ( object
                [ "id" .= n
                , "request" .= request
                , "data" .= data'
                ]
            )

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

    let c =
            Client
                { clientLogger = logger
                , clientConn = conn
                , clientReqID = reqID
                , clientUsername = welcomeUsername welcome
                , clientTables = tables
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
