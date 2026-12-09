{-# LANGUAGE OverloadedStrings #-}

module Client.Records (
    Welcome (..),
    Table (..),
    TableRemoved (..),
    TableJoined (..),
    Chat (..),
    GameInit (..),
    CardIdentity (..),
    GameEvent (..),
    DrawEvent (..),
    DiscardEvent (..),
    Clue (..),
    ClueEvent (..),
    PlayEvent (..),
    MisplayEvent (..),
    TurnEvent (..),
    GameState (..),
    GameFinished (..),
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

data GameEvent
    = Draw DrawEvent
    | Discard DiscardEvent
    | Clue ClueEvent
    | Play PlayEvent
    | Misplay MisplayEvent
    | Turn TurnEvent
    | UnknownEvent String Object
    deriving (Show)
instance FromJSON GameEvent where
    parseJSON = withObject "GameEvent" $ \o -> do
        typ <- o .: "type"
        case typ :: String of
            "draw" -> Draw <$> parseJSON (Object o)
            "discard" -> Discard <$> parseJSON (Object o)
            "clue" -> Clue <$> parseJSON (Object o)
            "play" -> Play <$> parseJSON (Object o)
            "misplay" -> Misplay <$> parseJSON (Object o)
            "turn" -> Turn <$> parseJSON (Object o)
            other -> pure (UnknownEvent other o)

data DrawEvent = DrawEvent
    { drawEventIdentity :: Maybe CardIdentity
    , drawEventOrder :: Int
    , drawEventPlayerIndex :: Int
    }
    deriving (Show)
instance FromJSON DrawEvent where
    parseJSON = withObject "DrawEvent" $ \o -> do
        DrawEvent
            <$> o .:? "identity"
            <*> o .: "order"
            <*> o .: "playerIndex"

data DiscardEvent = DiscardEvent
    { discardEventIdentity :: CardIdentity
    , discardEventOrder :: Int
    , discardEventPlayerIndex :: Int
    }
    deriving (Show)
instance FromJSON DiscardEvent where
    parseJSON = withObject "DiscardEvent" $ \o -> do
        DiscardEvent
            <$> o .: "identity"
            <*> o .: "order"
            <*> o .: "playerIndex"

data Clue
    = ColorClue Int
    | RankClue Int
    deriving (Show)
instance FromJSON Clue where
    parseJSON = withObject "ClueEvent" $ \o -> do
        typ <- o .: "type"
        case typ :: String of
            "color" -> ColorClue <$> o .: "color"
            "rank" -> RankClue <$> o .: "rank"
            other -> fail ("Unknown clue type: " ++ other)

data ClueEvent = ClueEvent
    { clueEventClue :: Clue
    , clueEventOrders :: [Int]
    , clueEventPlayerIndex :: Int
    , clueEventReceiverIndex :: Int
    }
    deriving (Show)
instance FromJSON ClueEvent where
    parseJSON = withObject "ClueEvent" $ \o -> do
        ClueEvent
            <$> o .: "clue"
            <*> o .: "orders"
            <*> o .: "playerIndex"
            <*> o .: "receiverIndex"

data PlayEvent = PlayEvent
    { playEventIdentity :: CardIdentity
    , playEventOrder :: Int
    , playEventPlayerIndex :: Int
    }
    deriving (Show)
instance FromJSON PlayEvent where
    parseJSON = withObject "PlayEvent" $ \o -> do
        PlayEvent
            <$> o .: "identity"
            <*> o .: "order"
            <*> o .: "playerIndex"

data MisplayEvent = MisplayEvent
    { misplayEventIdentity :: CardIdentity
    , misplayEventOrder :: Int
    , misplayEventPlayerIndex :: Int
    }
    deriving (Show)
instance FromJSON MisplayEvent where
    parseJSON = withObject "MisplayEvent" $ \o -> do
        MisplayEvent
            <$> o .: "identity"
            <*> o .: "order"
            <*> o .: "playerIndex"

data TurnEvent = TurnEvent
    { turnEventCurrentPlayerIndex :: Int
    , turnEventTurn :: Int
    }
    deriving (Show)
instance FromJSON TurnEvent where
    parseJSON = withObject "TurnEvent" $ \o -> do
        TurnEvent
            <$> o .: "currentPlayerIndex"
            <*> o .: "turn"

data GameState = GameState
    { gameStateEvents :: [GameEvent]
    , gameStateTableID :: Int
    }
    deriving (Show)
instance FromJSON GameState where
    parseJSON = withObject "GameState" $ \o -> do
        GameState
            <$> o .: "events"
            <*> o .: "tableId"

newtype GameFinished = GameFinished
    { gameFinishedTableID :: Int
    }
    deriving (Show)
instance FromJSON GameFinished where
    parseJSON = withObject "GameFinished" $ \o -> do
        GameFinished
            <$> o .: "tableId"
