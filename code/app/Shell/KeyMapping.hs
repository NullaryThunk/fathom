
module Shell.KeyMapping(keyMap, getActionFromKey) where

import Data.Map(Map)
import qualified Data.Map as Map
import qualified Graphics.Vty as V
import Fathom.Commands
import Fathom.Geography.Direction
import Shell.Action


playingKeys :: Map V.Key (Action Command)
playingKeys = Map.insert (V.KChar 'q') Quit $ fmap Do keyMap 

welcomeKeys :: Map V.Key (Action WelcomeAction)
welcomeKeys = Map.insert (V.KChar 'q') Quit $ Map.fromList [ (V.KEnter, Do StartGame )]

keyMap :: Map V.Key Command
keyMap = Map.fromList
    -- vi-keys
    [ (V.KChar 'h', Move West)
    , (V.KChar 'j', Move South)
    , (V.KChar 'k', Move North)
    , (V.KChar 'l', Move East)
    , (V.KChar 'y', Move NorthWest)
    , (V.KChar 'u', Move NorthEast)
    , (V.KChar 'b', Move SouthWest)
    , (V.KChar 'n', Move SouthEast)
    -- arrows and keypad
    , (V.KUp,        Move North)
    , (V.KDown,      Move South)
    , (V.KLeft,      Move West)
    , (V.KRight,     Move East)
    , (V.KUpLeft,    Move NorthWest)
    , (V.KUpRight,   Move NorthEast)
    , (V.KDownLeft,  Move SouthWest)
    , (V.KDownRight, Move SouthEast)
    , (V.KHome,      Move NorthWest)
    , (V.KPageUp,    Move NorthEast)
    , (V.KEnd,       Move SouthWest)
    , (V.KPageDown,  Move SouthEast)
    -- waiting
    , (V.KChar '5', Wait)
    , (V.KChar '.', Wait)
    ]

getActionFromKey :: V.Key -> Maybe (Action Command)
getActionFromKey key = Map.lookup key playingKeys
