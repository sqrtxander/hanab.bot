{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

{- | Chat handling. `/join` is the only command: a private `/join` from a
user joins that user's pregame table.
-}
module Client.Chat (handleChat) where

import Client.Records
import Client.State

import Data.Aeson
import Data.IORef (readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)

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
