{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Commit notes, then dispatch one game event to the strategy interpret
functions. Rules updates live in Game.Rules and run inside interpret.
Unknown events leave the game unchanged and return a warning the client logs.
-}
module Client.Fold (
    applyGameEvent,
) where

import Data.Map.Strict qualified as Map
import GameEvents
import Strategy

{- | Merge gameNewNotes into gameNotes and clear the delta buffer.
Run before each event so interpret always starts with an empty gameNewNotes
and a complete gameNotes.
-}
commitNewNotes :: Game s -> Game s
commitNewNotes game@Game{..} =
    game
        { gameNotes =
            Map.unionWith
                ( \(CardNote turn newText) (CardNote _ oldText) ->
                    CardNote turn $ oldText ++ "|" ++ formatNote (CardNote turn newText)
                )
                gameNewNotes
                gameNotes
        , gameNewNotes = Map.empty
        }

{- | Commit pending notes, then apply one event via strategy interpret.
After this, gameNewNotes holds only notes from that interpret.
-}
applyGameEvent :: forall s. (Bot s) => Game s -> GameEvent -> (Game s, [String])
applyGameEvent game = handleGameEvent (commitNewNotes game)

handleGameEvent :: forall s. (Bot s) => Game s -> GameEvent -> (Game s, [String])
handleGameEvent game (Draw ev) = (interpretDraw game ev, [])
handleGameEvent game (Clue ev) = (interpretClue game ev, [])
handleGameEvent game (Discard ev) = (interpretDiscard game ev, [])
handleGameEvent game (Play ev) = (interpretPlay game ev, [])
handleGameEvent game (Misplay ev) = (interpretMisplay game ev, [])
handleGameEvent game (Turn ev) = (interpretTurn game ev, [])
handleGameEvent game (UnknownEvent event obj) =
    (game, ["Ignored unknown game event: " ++ event ++ " " ++ show obj])
