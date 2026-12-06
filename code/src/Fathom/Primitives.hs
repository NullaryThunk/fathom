module Fathom.Primitives (Position(..)) where

data Position = Position { xPos :: !Int, yPos :: !Int} deriving (Show, Eq)
