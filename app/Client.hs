{-# LANGUAGE OverloadedStrings #-}

module Client (client) where

import Control.Concurrent (forkIO)
import Control.Exception (try)
import Control.Monad (forever, unless, void)
import Data.Aeson
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString.Lazy qualified as BL
import Data.Text (pack)
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Network.WebSockets qualified as WS
import System.Log.Logger

prettyValue :: Value -> String
prettyValue = TL.unpack . TLE.decodeUtf8 . encodePretty

client :: WS.ClientApp ()
client conn = do
    logger <- getLogger "hanab-bot.client"
    logL logger INFO "Successfully connected to server."

    void . forkIO $ do
        r <-
            try
                ( forever $ do
                    msg <- WS.receiveData conn :: IO BL.ByteString
                    case eitherDecode msg :: Either String Value of
                        Left err -> logL logger WARNING ("Could not decode message: " ++ err)
                        Right v -> logL logger DEBUG ("Received message:\n" ++ prettyValue v)
                )
        case r of
            Left (e :: WS.ConnectionException) -> logL logger INFO ("Connection closed: " ++ show e)
            Right () -> pure ()

    let loop = do
            line <- getLine
            unless (null line) $ do
                WS.sendTextData conn (pack line)
                loop

    loop
    logL logger INFO "Connection closed."
