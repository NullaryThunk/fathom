module Fathom.Mapping.Generation (room) where

import Fathom.Geography.Rectangle
import Fathom.Mapping.Level
import Fathom.Primitives

room :: Rectangle -> Maybe (Level, Position)
room rect@(Rect o _ _) = fmap (\l -> (l, o)) (fromFloor $ positionsIn rect)
