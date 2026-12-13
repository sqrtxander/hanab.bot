{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

{- | The client's shared state: the `Client` record and the send plumbing.
Kept in its own module so `Client.Lobby` and `Client.Chat` can use them
without importing `Client` itself.
-}
module Client.State (
    Client (..),
    send,
    sendWithCallback,
) where

import Client.Records (Table)
import Strategy (StrategyGame)

import Data.Aeson
import Data.IORef (IORef, atomicModifyIORef')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Network.WebSockets qualified as WS
import System.Log.Logger (Logger)

data Client = Client
    { clientLogger :: Logger
    , clientConn :: WS.Connection
    , clientReqID :: IORef Int
    , clientUsername :: String
    , clientTables :: IORef (Map Int Table)
    , clientPending :: IORef (Map Int (Maybe Value -> IO ()))
    , clientGames :: IORef (Map Int StrategyGame)
    , clientPendingMoves :: IORef (Set Int)
    }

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
