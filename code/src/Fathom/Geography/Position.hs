module Fathom.Geography.Position (Position(..), manhattan) where

data Position = Position { xPos :: !Int, yPos :: !Int} deriving (Show, Eq)

manhattan :: Position -> Position -> Int
manhattan (Position fx fy) (Position tx ty) = abs (fx - tx) + abs(fy - ty)
