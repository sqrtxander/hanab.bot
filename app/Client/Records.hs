{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module Client.Records (
    Welcome (..),
    Table (..),
    TableRemoved (..),
    TableJoined (..),
    Chat (..),
    GameInit (..),
    GameState (..),
    GameFinished (..),
) where

import Data.Aeson
import GHC.Generics (Generic)
import GameEvents (GameEvent, genericFromJSON)

data Welcome = Welcome
    { welcomePlayingAtTables :: [Int]
    , welcomeTables :: [Table]
    , welcomeUsername :: String
    }
    deriving (Show, Generic)
instance FromJSON Welcome where
    parseJSON = genericFromJSON "welcome"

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

newtype TableRemoved = TableRemoved
    { tableRemovedTableId :: Int
    }
    deriving (Show, Generic)
instance FromJSON TableRemoved where
    parseJSON = genericFromJSON "tableRemoved"

data TableJoined = TableJoined
    { tableJoinedStage :: String
    , tableJoinedTableId :: Int
    }
    deriving (Show, Generic)
instance FromJSON TableJoined where
    parseJSON = genericFromJSON "tableJoined"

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

data GameInit = GameInit
    { gameInitOurPlayerIndex :: Int
    , gameInitType :: String
    , gameInitPlayerNames :: [String]
    }
instance FromJSON GameInit where
    parseJSON = withObject "GameInit" $ \o -> do
        mode <- o .: "mode"
        GameInit
            <$> mode .: "ourPlayerIndex"
            <*> mode .: "type"
            <*> o .: "playerNames"

data GameState = GameState
    { gameStateEvents :: [GameEvent]
    , gameStateTableId :: Int
    }
    deriving (Show, Generic)
instance FromJSON GameState where
    parseJSON = genericFromJSON "gameState"

newtype GameFinished = GameFinished
    { gameFinishedTableId :: Int
    }
    deriving (Show, Generic)
instance FromJSON GameFinished where
    parseJSON = genericFromJSON "gameFinished"
