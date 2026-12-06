module Game (Game) where

import Card (Card)
import Player (Player)

data Game = Game
    { clue_tokens :: Int
    , strikes :: Int
    , players :: [Player]
    , deck_remaining :: Int
    , our_player_index :: Int
    , play_stacks :: [Int]
    , discard_pile :: [Card]
    , turn :: Int
    , current_player_index :: Int
    }
