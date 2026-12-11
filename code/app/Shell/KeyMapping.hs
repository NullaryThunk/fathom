module Shell.KeyMapping(keyMap, getCommandFromKey) where

import Data.Map(Map)
import qualified Data.Map as Map
import qualified Graphics.Vty as V
import Fathom.Commands
import Fathom.Geography.Direction

keyMap :: Map V.Key Command
keyMap = Map.fromList $ 
    zip [V.KChar 'h', V.KChar 'j', V.KChar 'k', V.KChar 'l', V.KChar 'y', V.KChar 'u',V.KChar 'b', V.KChar 'n'] 
    (fmap Move [West, South, North, East, NorthWest, NorthEast, SouthWest, SouthEast])
    ++   zip [V.KPageDown, V.KPageUp, V.KHome, V.KEnd, V.KUp, V.KUpLeft, V.KUpRight, V.KDown, V.KDownLeft, V.KDownRight , V.KLeft, V.KRight]
         (fmap Move [SouthEast, NorthEast, NorthWest, SouthWest, North, NorthWest, NorthEast, South, SouthWest, SouthEast, West, East])
    ++   zip [V.KChar '5', V.KChar '.'] [ Wait, Wait]

getCommandFromKey :: V.Key -> Maybe Command
getCommandFromKey key = Map.lookup key keyMap