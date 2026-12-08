{-# LANGUAGE OverloadedStrings #-}

module Client.Records (
    Welcome (..),
    Table (..),
    TableRemoved (..),
    TableJoined (..),
    Chat (..),
    GameInit (..),
    CardIdentity (..),
    GameStateEvent (..),
    GameState (..),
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

newtype TableRemoved = TableRemoved
    { tableRemovedID :: Int
    }
instance FromJSON TableRemoved where
    parseJSON = withObject "TableRemoved" $ \o -> do
        TableRemoved
            <$> o .: "tableId"

data TableJoined = TableJoined
    { tableJoinedStage :: String
    , tableJoinedTableID :: Int
    }
instance FromJSON TableJoined where
    parseJSON = withObject "TableJoined" $ \o -> do
        TableJoined
            <$> o .: "stage"
            <*> o .: "tableId"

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

data CardIdentity = CardIdentity
    { cardIdentityRank :: Int
    , cardIdentitySuitIndex :: Int
    }
    deriving (Show)
instance FromJSON CardIdentity where
    parseJSON = withObject "CardIdentity" $ \o -> do
        CardIdentity
            <$> o .: "rank"
            <*> o .: "suitIndex"

data GameStateEvent = GameStateEvent
    { gameStateIdentity :: Maybe CardIdentity
    , gameStateEventOrder :: Int
    , gameStateEventPlayerIndex :: Int
    , gameStateEventType :: String
    }
    deriving (Show)
instance FromJSON GameStateEvent where
    parseJSON = withObject "GameStateEvent" $ \o -> do
        GameStateEvent
            <$> o .:? "identity"
            <*> o .: "order"
            <*> o .: "playerIndex"
            <*> o .: "type"

data GameState = GameState
    { gameStateEvents :: [GameStateEvent]
    , gameStateTableID :: Int
    }
    deriving (Show)
instance FromJSON GameState where
    parseJSON = withObject "GameState" $ \o -> do
        GameState
            <$> o .: "events"
            <*> o .: "tableId"
