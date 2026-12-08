module Fathom.Mapping.Level(Level, Tile(..), tileAt) where

import Data.Map(Map)
import qualified Data.Map as Map
 
import Fathom.Primitives

data Tile = Wall | Floor deriving (Show, Eq)

newtype Level = Level (Map Position Tile) deriving (Show, Eq)

tileAt :: Position -> Level -> Maybe Tile
tileAt p (Level tiles) = Map.lookup p tiles

