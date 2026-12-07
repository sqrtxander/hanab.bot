{-# LANGUAGE OverloadedStrings #-}

module Client (client) where

import Control.Exception (try)
import Control.Monad (forever)
import Data.Aeson
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Network.WebSockets qualified as WS
import System.Log.Logger

data Env = Env
    { envLogger :: Logger
    , envConn :: WS.Connection
    , envReqID :: IORef Int
    }

data ChatData = ChatData
    { chatAuthorType :: String
    , chatAuthorUser :: String
    , chatType :: String
    , chatText :: String
    }
instance FromJSON ChatData where
    parseJSON = withObject "ChatData" $ \o -> do
        kind <- o .: "kind"
        author <- kind .: "author"
        ChatData
            <$> author .: "type"
            <*> author .: "username"
            <*> kind .: "type"
            <*> o .: "text"

prettyValue :: Value -> String
prettyValue = TL.unpack . TLE.decodeUtf8 . encodePretty

handleMessage :: Env -> Value -> IO ()
handleMessage env (Object obj)
    | Just ev <- KM.lookup "event" obj = handleEvent env ev data'
    | Just rep <- KM.lookup "reply" obj = handleReply (envLogger env) rep data' error'
    | otherwise = logL (envLogger env) WARNING "Message has neither an \"event\" nor a \"reply\" key."
  where
    data' = KM.lookup "data" obj
    error' = KM.lookup "error" obj
handleMessage env _ = logL (envLogger env) WARNING "Message was not a JSON object."

handleEvent :: Env -> Value -> Maybe Value -> IO ()
handleEvent env ev Nothing = logL (envLogger env) WARNING ("No data received with event: " ++ show ev ++ ".")
handleEvent env ev (Just data') = do
    logL (envLogger env) INFO ("Received event: " ++ show ev ++ ".")
    onEvent env ev data'

onEvent :: Env -> Value -> Value -> IO ()
onEvent env "chat" data' =
    case fromJSON data' of
        Success (c :: ChatData) -> handleChat env c
        Error err -> logL (envLogger env) WARNING ("Bad chat payload: " ++ err)
-- onEvent env "welcome" data'
-- onEvent env "warning" data'
-- onEvent env "error" data'
-- onEvent env "table" data'
-- onEvent env "tableRemoved" data'
-- onEvent env "tableJoined" data'
onEvent env ev _ = logL (envLogger env) DEBUG ("Ignoring unhandled event: " ++ show ev ++ ".")

handleChat :: Env -> ChatData -> IO ()
handleChat
    env
    ChatData
        { chatAuthorType = "user"
        , chatAuthorUser = from
        , chatType = "private"
        , chatText = ('/' : command)
        } = onChatCommand env command from
handleChat _ _ = pure ()

onChatCommand :: Env -> String -> String -> IO ()
onChatCommand env command from =
    send env "chatPm" (object ["text" .= ("Unknown command: " ++ command ++ "."), "recipient" .= from])

send :: Env -> String -> Value -> IO ()
send env request data' = do
    n <- atomicModifyIORef' (envReqID env) (\i -> (i + 1, i))
    WS.sendTextData (envConn env) $ encode (object ["id" .= n, "request" .= request, "data" .= data'])

handleReply :: Logger -> Value -> Maybe Value -> Maybe Value -> IO ()
handleReply logger rep _data' _error' = logL logger INFO ("Got reply: " ++ show rep)

client :: WS.ClientApp ()
client conn = do
    logger <- getLogger "hanab-bot.client"
    logL logger INFO "Successfully connected to server."

    env <- Env logger conn <$> newIORef 1

    r <-
        try
            ( forever $ do
                msg <- WS.receiveData conn :: IO BL.ByteString
                case eitherDecode msg :: Either String Value of
                    Left err -> logL logger WARNING ("Could not decode message: " ++ err)
                    Right v -> do
                        logL logger DEBUG ("Received message:\n" ++ prettyValue v)
                        handleMessage env v
            )
    case r of
        Left (e :: WS.ConnectionException) -> logL logger INFO ("Connection closed: " ++ show e)
        Right () -> pure ()
