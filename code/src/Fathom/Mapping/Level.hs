module Fathom.Mapping.Level(Level, Tile(..), tileAt, fromFloor) where

import Data.Map(Map)
import qualified Data.Map as Map
import Data.Set(Set, (\\))
import qualified Data.Set as Set 
    
import Fathom.Primitives
import Fathom.Geography.Direction

data Tile = Wall | Floor deriving (Show, Eq)

newtype Level = Level (Map Position Tile) deriving (Show, Eq)

tileAt :: Position -> Level -> Maybe Tile
tileAt p (Level tiles) = Map.lookup p tiles

fromFloor :: Set Position -> Maybe Level
fromFloor floorPositions
    | Set.null floorPositions   = Nothing
    | otherwise                 = Just $ Level $ setTile Wall borderNeighbours <> setTile Floor floorPositions 
    where 
        allNeighbours = foldMap neighbours floorPositions
        borderNeighbours = allNeighbours \\ floorPositions

setTile :: Tile -> Set Position -> Map Position Tile
setTile t s = Map.fromSet (\_ -> t) s        