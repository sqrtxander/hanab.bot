{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module GameEvents (
    CardIdentity (..),
    Clue (..),
    Move (..),
    CardNote (..),
    GameEvent (..),
    DrawEvent (..),
    DiscardEvent (..),
    ClueEvent (..),
    PlayEvent (..),
    MisplayEvent (..),
    TurnEvent (..),
    lowerFirst,
    genericFromJSON,
    formatNote,
) where

import Data.Aeson
import Data.Aeson.Types (Parser)
import Data.Char (toLower)
import GHC.Generics (Generic, Rep)

{- | Drop a field prefix and lowercase the first character of the remainder,
so @<prefix>FooBar@ maps to the wire key @"fooBar"@.
-}
lowerFirst :: String -> String -> String
lowerFirst prefix s = case drop (length prefix) s of
    (c : cs) -> toLower c : cs
    [] -> []

{- | Generic JSON parsing for records whose field names are @<prefix>Key@
where @prefix@ is the type name (e.g. @welcomeUsername@ for @Welcome@).
-}
genericFromJSON :: (Generic a, GFromJSON Zero (Rep a)) => String -> Value -> Parser a
genericFromJSON prefix = genericParseJSON defaultOptions{fieldLabelModifier = lowerFirst prefix}

-- | CardIdentity rank suit
data CardIdentity = CardIdentity
    { cardIdentityRank :: Int
    , cardIdentitySuitIndex :: Int
    }
    deriving (Show, Generic, Eq, Ord)
instance FromJSON CardIdentity where
    parseJSON = genericFromJSON "cardIdentity"

data Clue
    = ColorClue Int
    | RankClue Int
    deriving (Show)
instance FromJSON Clue where
    parseJSON = withObject "Clue" $ \o -> do
        typ <- o .: "type"
        case typ :: String of
            "color" -> ColorClue <$> o .: "color"
            "rank" -> RankClue <$> o .: "rank"
            other -> fail ("Unknown clue type: " ++ other)
instance ToJSON Clue where
    toJSON (ColorClue color) =
        object
            [ "type" .= ("color" :: String)
            , "color" .= color
            ]
    toJSON (RankClue rank) =
        object
            [ "type" .= ("rank" :: String)
            , "rank" .= rank
            ]

data Move
    = MoveClue {moveReceiverIndex :: Int, moveClue :: Clue}
    | MoveDiscard {moveOrder :: Int}
    | MovePlay {moveOrder :: Int}

instance ToJSON Move where
    toJSON MoveClue{..} =
        object
            [ "type" .= ("clue" :: String)
            , "receiverIndex" .= moveReceiverIndex
            , "clue" .= toJSON moveClue
            ]
    toJSON MoveDiscard{..} =
        object
            [ "type" .= ("discard" :: String)
            , "order" .= moveOrder
            ]
    toJSON MovePlay{..} =
        object
            [ "type" .= ("play" :: String)
            , "order" .= moveOrder
            ]

-- | Note text for a card (map key is card order).
data CardNote = CardNote
    { cardNoteTurn :: Int
    , cardNoteText :: String
    }
    deriving (Show, Eq)

formatNote :: CardNote -> String
formatNote CardNote{..} = "T" ++ show (cardNoteTurn + 1) ++ ": " ++ cardNoteText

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
    deriving (Show, Generic)
instance FromJSON DrawEvent where
    parseJSON = genericFromJSON "drawEvent"

data DiscardEvent = DiscardEvent
    { discardEventIdentity :: CardIdentity
    , discardEventOrder :: Int
    , discardEventPlayerIndex :: Int
    }
    deriving (Show, Generic)
instance FromJSON DiscardEvent where
    parseJSON = genericFromJSON "discardEvent"

data ClueEvent = ClueEvent
    { clueEventClue :: Clue
    , clueEventOrders :: [Int]
    , clueEventPlayerIndex :: Int
    , clueEventReceiverIndex :: Int
    }
    deriving (Show, Generic)
instance FromJSON ClueEvent where
    parseJSON = genericFromJSON "clueEvent"

data PlayEvent = PlayEvent
    { playEventIdentity :: CardIdentity
    , playEventOrder :: Int
    , playEventPlayerIndex :: Int
    }
    deriving (Show, Generic)
instance FromJSON PlayEvent where
    parseJSON = genericFromJSON "playEvent"

data MisplayEvent = MisplayEvent
    { misplayEventIdentity :: CardIdentity
    , misplayEventOrder :: Int
    , misplayEventPlayerIndex :: Int
    }
    deriving (Show, Generic)
instance FromJSON MisplayEvent where
    parseJSON = genericFromJSON "misplayEvent"

data TurnEvent = TurnEvent
    { turnEventCurrentPlayerIndex :: Int
    , turnEventTurn :: Int
    }
    deriving (Show, Generic)
instance FromJSON TurnEvent where
    parseJSON = genericFromJSON "turnEvent"
