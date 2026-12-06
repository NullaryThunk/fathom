module Fathom.Primitives (Position(..), Direction(..)) where

data Position = Position { xPos :: !Int, yPos :: !Int} deriving (Show, Eq)

data Direction = North | East | South | West deriving(Show, Eq)

