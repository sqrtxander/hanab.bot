{-# LANGUAGE OverloadedStrings #-}

module Client.Records (
    Welcome (..),
    Table (..),
    TableRemoved (..),
    Chat (..),
) where

import Data.Aeson

data Welcome = Welcome
    { welcomePlayingAtTables :: [Int]
    , welcomeTables :: [Table]
    , welcomeUsername :: String
    }
    deriving (Show)
instance FromJSON Welcome where
    parseJSON = withObject "Welcome" $ \o -> do
        Welcome
            <$> o .: "playingAtTables"
            <*> o .: "tables"
            <*> o .: "username"

data Table = Table
    { tableOwner :: String
    , tablePasswordProtected :: Bool
    , tablePhase :: String
    , tablePlayerNames :: [String]
    , tableMaxPlayers :: Int
    , tableID :: Int
    }
    deriving (Show)
instance FromJSON Table where
    parseJSON = withObject "Table" $ \o -> do
        owner <- o .: "owner"
        phase <- o .: "phase"
        settings <- o .: "settings"
        Table
            <$> owner .: "username"
            <*> o .: "passwordProtected"
            <*> phase .: "type"
            <*> o .: "playerNames"
            <*> settings .: "maxPlayers"
            <*> o .: "tableId"

data TableRemoved where
    TableRemoved :: {tableRemovedID :: Int} -> TableRemoved
instance FromJSON TableRemoved where
    parseJSON = withObject "TableRemoved" $ \o -> do
        TableRemoved
            <$> o .: "tableId"

data Chat = Chat
    { chatAuthorType :: String
    , chatAuthor :: String
    , chatRecipient :: String
    , chatType :: String
    , chatText :: String
    }
    deriving (Show)
instance FromJSON Chat where
    parseJSON = withObject "Chat" $ \o -> do
        kind <- o .: "kind"
        author <- kind .: "author"
        Chat
            <$> author .: "type"
            <*> author .: "username"
            <*> kind .: "recipient"
            <*> kind .: "type"
            <*> o .: "text"
