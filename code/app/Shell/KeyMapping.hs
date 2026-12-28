
module Shell.KeyMapping(welcomeKeys, playingKeys) where

import Data.Map(Map)
import qualified Data.Map as Map
import qualified Graphics.Vty as V
import Fathom.Commands
import Fathom.Geography.Direction
import Shell.ShellAction

welcomeKeys :: Map V.Key (ShellAction WelcomeAction)
welcomeKeys = addQuit $ Map.fromList [ (V.KEnter, Do StartGame )]

playingKeys :: Map V.Key (ShellAction Command)
playingKeys = addQuit $ foldr Map.union Map.empty 
    [
        fmap Do waitKeys,
        fmap Do moveKeys
    ]

moveKeys :: Map V.Key Command
moveKeys =  fmap Move directionKeys

waitKeys :: Map V.Key Command
waitKeys = Map.fromList
    [ (V.KChar '5', Wait)
    , (V.KChar '.', Wait)
    ]

directionKeys :: Map V.Key Direction
directionKeys = Map.fromList
    -- vi-keys
    [ (V.KChar 'h', West)
    , (V.KChar 'j', South)
    , (V.KChar 'k', North)
    , (V.KChar 'l', East)
    , (V.KChar 'y', NorthWest)
    , (V.KChar 'u', NorthEast)
    , (V.KChar 'b', SouthWest)
    , (V.KChar 'n', SouthEast)
    -- arrows and keypad
    , (V.KUp,        North)
    , (V.KDown,      South)
    , (V.KLeft,      West)
    , (V.KRight,     East)
    , (V.KUpLeft,    NorthWest)
    , (V.KUpRight,   NorthEast)
    , (V.KDownLeft,  SouthWest)
    , (V.KDownRight, SouthEast)
    , (V.KHome,      NorthWest)
    , (V.KPageUp,    NorthEast)
    , (V.KEnd,       SouthWest)
    , (V.KPageDown,  SouthEast)
    -- waiting

    ]
addQuit :: Map V.Key (ShellAction a) -> Map V.Key (ShellAction a)
addQuit = Map.insert (V.KChar 'q') Quit