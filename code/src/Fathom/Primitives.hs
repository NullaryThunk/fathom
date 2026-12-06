module Fathom.Primitives (FathomState(..),Position(..)) where

data Position = Position { xPos :: !Int, yPos :: !Int} deriving (Show, Eq)

data FathomState = FathomState Position