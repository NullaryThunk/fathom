module Fathom.Mapping.Level(Level) where

import Data.Map(Map)
import qualified Data.Map as Map
 
import Fathom.Primitives

data Tile = Wall | Floor 

data Level = Level { tiles :: Map Position Tile }