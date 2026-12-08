module Fathom.Mapping.Level(Level, Tile(..), tileAt, fromFloor, bounds) where

import Data.Map(Map)
import qualified Data.Map as Map
import Data.Set(Set, (\\))
import qualified Data.Set as Set 
import Fathom.Primitives
import Fathom.Geography.Direction
import Fathom.Geography.Rectangle

data Tile = Wall | Floor deriving (Show, Eq)

data Level = Level (Map Position Tile) Rectangle deriving (Show, Eq)

tileAt :: Position -> Level -> Maybe Tile
tileAt p (Level t _) = Map.lookup p t

fromFloor :: Set Position -> Maybe Level
fromFloor floorPositions
    | Set.null floorPositions   = Nothing
    | otherwise                 = do 
        lvlBounds <- mkRectangle origin width height
        let lvlTiles = setTile Wall borderNeighbours <> setTile Floor floorPositions
        return (Level lvlTiles lvlBounds)
    where 
        allNeighbours = foldMap neighbours floorPositions
        borderNeighbours = allNeighbours \\ floorPositions
        allTilePositions = allNeighbours <> floorPositions
        
        origin = Position  (minimum $ Set.map xPos allTilePositions) (minimum $ Set.map yPos allTilePositions)
        farCorner = Position (maximum $ Set.map xPos allTilePositions) (maximum $ Set.map yPos allTilePositions)
        width = (xPos farCorner - xPos origin) + 1
        height = (yPos farCorner - yPos origin) + 1

setTile :: Tile -> Set Position -> Map Position Tile
setTile t s = Map.fromSet (\_ -> t) s

bounds :: Level -> Rectangle
bounds (Level _ b) = b        
