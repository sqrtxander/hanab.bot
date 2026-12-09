{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Client (client, module Client.Records) where

import Card
import Client.Records
import Game
import Player

import Control.Exception (try)
import Control.Monad (foldM, forever, guard)
import Data.Aeson
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Sequence qualified as Seq
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Network.WebSockets qualified as WS
import System.Log.Logger
import Text.Pretty.Simple (pShow)

data Client = Client
    { clientLogger :: Logger
    , clientConn :: WS.Connection
    , clientReqID :: IORef Int
    , clientUsername :: String
    , clientTables :: IORef (Map Int Table)
    , clientPending :: IORef (Map Int (Maybe Value -> IO ()))
    , clientGames :: IORef (Map Int Game)
    }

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
        Success (d :: Table) -> do
            leaveIfAlone c d
            modifyIORef' clientTables (Map.insert (tableID d) d)
        Error err -> logL clientLogger WARNING ("Bad table data: " ++ err)
onEvent Client{..} "tableRemoved" data' =
    case fromJSON data' of
        Success (d :: TableRemoved) -> modifyIORef' clientTables (Map.delete (tableRemovedID d))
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

handleWelcome :: Client -> Welcome -> IO ()
handleWelcome Client{..} wel = logL clientLogger WARNING ("Received another welcome payload: " ++ show wel)

handleTableJoined :: Client -> TableJoined -> IO ()
handleTableJoined c TableJoined{tableJoinedStage = "replay", ..} =
    send c "tableUnattend" (object ["tableId" .= tableJoinedTableID])
handleTableJoined c TableJoined{..}
    | tableJoinedStage == "justStarted" || tableJoinedStage == "playing" =
        sendWithCallback c "gameInitLoad" (object ["tableId" .= tableJoinedTableID]) (handleGameInit tableJoinedTableID)
    | otherwise = pure ()

handleGameInit :: Int -> Client -> Maybe Value -> IO ()
handleGameInit tableID c@Client{..} (Just data') =
    case fromJSON data' of
        Success (d :: GameInit) -> do
            let game = initGame tableID d
            atomicModifyIORef' clientGames (\m -> (Map.insert tableID game m, ()))
            logL clientLogger INFO ("Received game: " ++ show game)
            send c "gameStateLoad" (object ["tableId" .= tableID])
        Error err -> logL clientLogger WARNING ("Bad gameInit data: " ++ err)
handleGameInit _ _ _ = pure ()

getGame :: Client -> Int -> IO (Maybe Game)
getGame Client{..} tableID = Map.lookup tableID <$> readIORef clientGames

handleGameState :: Client -> GameState -> IO ()
handleGameState c@Client{..} GameState{..} = do
    mGame <- getGame c gameStateTableID
    case mGame of
        Nothing -> logL clientLogger WARNING ("Received gameState for an unknown game: " ++ show gameStateTableID)
        Just game -> do
            case foldM onGameEvent game gameStateEvents of
                Left err -> logL clientLogger ERROR err
                Right game' -> do
                    atomicModifyIORef' clientGames (\m -> (Map.insert gameStateTableID game' m, ()))
                    logL
                        clientLogger
                        DEBUG
                        ("Game state at table " ++ show gameStateTableID ++ ": " ++ TL.unpack (pShow game'))
                    send c "gameLoaded" (object ["tableId" .= gameStateTableID])
                    case gameCurrentPlayerIndex game' == gameOurPlayerIndex game' of
                        True -> send c "playerAction" (object ["tableId" .= gameStateTableID, "action" .= decideMove game'])
                        False -> pure ()

onGameEvent :: Game -> GameEvent -> Either String Game
onGameEvent game@Game{..} (Draw DrawEvent{..}) =
    Right
        game
            { gameDeckRemaining = gameDeckRemaining - 1
            , gamePlayers = gamePlayers'
            }
  where
    (suitIndex, rank) = case drawEventIdentity of
        Nothing -> (Nothing, Nothing)
        Just CardIdentity{..} -> (Just cardIdentitySuitIndex, Just cardIdentityRank)
    card = initCard suitIndex rank drawEventOrder
    gamePlayers' = Seq.adjust' (\p -> p{playerHand = card : playerHand p}) drawEventPlayerIndex gamePlayers
onGameEvent game@Game{..} (Clue ClueEvent{..}) =
    Right
        game
            { gameClueTokens = gameClueTokens - 1
            , gamePlayers = gamePlayers'
            }
  where
    updateCardRank rank card@Card{..}
        | cardOrder `elem` clueEventOrders =
            card
                { cardRank = Just rank
                , cardPossibleRanks = [rank]
                }
        | otherwise =
            card
                { cardPossibleRanks = filter (/= rank) cardPossibleRanks
                }
    updateCardColor color card@Card{..}
        | cardOrder `elem` clueEventOrders =
            card
                { cardSuitIndex = Just color
                , cardPossibleSuits = [color]
                }
        | otherwise =
            card
                { cardPossibleSuits = filter (/= color) cardPossibleSuits
                }
    gamePlayers' = case clueEventClue of
        ColorClue color ->
            Seq.adjust'
                (\p -> p{playerHand = map (updateCardColor color) (playerHand p)})
                clueEventReceiverIndex
                gamePlayers
        RankClue rank ->
            Seq.adjust'
                (\p -> p{playerHand = map (updateCardRank rank) (playerHand p)})
                clueEventReceiverIndex
                gamePlayers
onGameEvent game@Game{..} (Discard DiscardEvent{..}) =
    Right
        game
            { gameClueTokens = gameClueTokens + 1
            , gamePlayers = gamePlayers'
            , gameDiscardPile = gameDiscardPile'
            }
  where
    gamePlayers' =
        Seq.adjust'
            (\p -> p{playerHand = filter (\c -> cardOrder c /= discardEventOrder) (playerHand p)})
            discardEventPlayerIndex
            gamePlayers
    gameDiscardPile' =
        initCard
            (Just $ cardIdentitySuitIndex discardEventIdentity)
            (Just $ cardIdentityRank discardEventIdentity)
            discardEventOrder
            : gameDiscardPile
onGameEvent game@Game{..} (Play PlayEvent{..}) =
    Right
        game
            { gameClueTokens = gameClueTokens'
            , gamePlayers = gamePlayers'
            , gamePlayStacks = gamePlayStacks'
            }
  where
    gameClueTokens' = case cardIdentityRank playEventIdentity of
        5 -> gameClueTokens + 1
        _ -> gameClueTokens
    gamePlayers' =
        Seq.adjust'
            (\p -> p{playerHand = filter (\c -> cardOrder c /= playEventOrder) (playerHand p)})
            playEventPlayerIndex
            gamePlayers
    gamePlayStacks' =
        Seq.adjust'
            (\_ -> cardIdentityRank playEventIdentity)
            (cardIdentitySuitIndex playEventIdentity)
            gamePlayStacks
onGameEvent game@Game{..} (Misplay MisplayEvent{..}) =
    Right
        game
            { gameStrikes = gameStrikes + 1
            , gamePlayers = gamePlayers'
            , gameDiscardPile = gameDiscardPile'
            }
  where
    gamePlayers' =
        Seq.adjust'
            (\p -> p{playerHand = filter (\c -> cardOrder c /= misplayEventOrder) (playerHand p)})
            misplayEventPlayerIndex
            gamePlayers
    gameDiscardPile' =
        initCard
            (Just $ cardIdentitySuitIndex misplayEventIdentity)
            (Just $ cardIdentityRank misplayEventIdentity)
            misplayEventOrder
            : gameDiscardPile
onGameEvent game (Turn TurnEvent{..}) =
    Right
        game
            { gameTurn = turnEventTurn
            , gameCurrentPlayerIndex = turnEventCurrentPlayerIndex
            }
onGameEvent _ (UnknownEvent event obj) = Left ("Unimplemented game event: " ++ event ++ " " ++ prettyValue (Object obj))
onGameEvent _ ev = Left ("Unimplemented game event: " ++ show ev)

decideMove :: Game -> Value
decideMove g@Game{..}
    | gameClueTokens == 0 =
        object
            [ "type" .= ("discard" :: String)
            , "order" .= cardOrder (head $ playerHand $ ourPlayer g)
            ]
    | otherwise =
        object
            [ "type" .= ("clue" :: String)
            , "receiverIndex" .= receiverIndex
            , "clue"
                .= object
                    [ "type" .= ("rank" :: String)
                    , "rank" .= clueRank
                    ]
            ]
  where
    receiverIndex = (gameOurPlayerIndex + 1) `mod` Seq.length gamePlayers
    clueRank = cardRank $ head $ playerHand $ Seq.index gamePlayers receiverIndex

handleGameFinished :: Client -> GameFinished -> IO ()
handleGameFinished c@Client{..} GameFinished{..} = do
    send c "tableUnattend" (object ["tableId" .= gameFinishedTableID])
    atomicModifyIORef' clientGames (\m -> (Map.delete gameFinishedTableID m, ()))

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

sendWithCallback :: Client -> String -> Value -> (Client -> Maybe Value -> IO ()) -> IO ()
sendWithCallback c@Client{..} request data' callback = do
    n <- atomicModifyIORef' clientReqID (\i -> (i + 1, i))
    atomicModifyIORef' clientPending (\m -> (Map.insert n (callback c) m, ()))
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
    pending <- newIORef Map.empty
    games <- newIORef Map.empty

    let c =
            Client
                { clientLogger = logger
                , clientConn = conn
                , clientReqID = reqID
                , clientUsername = welcomeUsername welcome
                , clientTables = tables
                , clientPending = pending
                , clientGames = games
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
