module Fathom.Mapping.Level(Level, cellAt, fromFloor, bounds, updateCell) where

import Data.Map(Map)
import qualified Data.Map as Map
import Data.Set(Set, (\\))
import qualified Data.Set as Set 
import Fathom.Primitives
import Fathom.Geography.Direction
import Fathom.Geography.Rectangle
import Fathom.Mapping.Cell

data Level = Level (Map Position Cell) Rectangle deriving (Show, Eq)

cellAt :: Position -> Level -> Maybe Cell
cellAt p (Level t _) = Map.lookup p t

fromFloor :: Set Position -> Maybe Level
fromFloor floorPositions
    | Set.null floorPositions   = Nothing
    | otherwise                 = do 
        lvlBounds <- mkRectangle origin width height
        let lvlTiles = setTile wallCell borderNeighbours <> setTile floorCell floorPositions
        return (Level lvlTiles lvlBounds)
    where 
        allNeighbours = foldMap neighbours floorPositions
        borderNeighbours = allNeighbours \\ floorPositions
        allTilePositions = allNeighbours <> floorPositions
        
        origin = Position  (minimum $ Set.map xPos allTilePositions) (minimum $ Set.map yPos allTilePositions)
        farCorner = Position (maximum $ Set.map xPos allTilePositions) (maximum $ Set.map yPos allTilePositions)
        width = (xPos farCorner - xPos origin) + 1
        height = (yPos farCorner - yPos origin) + 1

setTile :: Cell -> Set Position -> Map Position Cell
setTile t = Map.fromSet $ const t

bounds :: Level -> Rectangle
bounds (Level _ b) = b


updateCell :: (Cell -> Cell) -> Position -> Level -> Level
updateCell f p (Level cells r) = Level (Map.adjust f p $ cells) r