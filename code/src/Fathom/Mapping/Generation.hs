{-# LANGUAGE TupleSections #-}
module Fathom.Mapping.Generation (room, rooms, CarveType (..)) where

import Fathom.Geography.Rectangle
import Fathom.Mapping.Level
import Fathom.Primitives
import Data.Set(Set)
import qualified Data.Set as Set

data CarveType = Add | Remove deriving (Show, Eq)

room :: Rectangle -> Maybe (Level, Position)
room rect@(Rect o _ _) = fmap (,o) (fromFloor $ positionsIn rect)

rooms :: [(Rectangle, CarveType)] -> Maybe (Level, Position)
rooms instructions = (,) <$> level <*> startPosition
    where   level = fromFloor carvedPositions
            carvedPositions = foldl' carve Set.empty instructions
            startPosition = Set.lookupMin carvedPositions
            
carve:: Set Position -> (Rectangle, CarveType) -> Set Position
carve layout (shape, Add) = Set.union layout $ positionsIn shape
carve layout (shape, Remove) = Set.difference layout $ positionsIn shape