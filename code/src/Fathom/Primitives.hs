module Fathom.Primitives (Position(..), Direction(..), translate, manhattan) where

data Position = Position { xPos :: !Int, yPos :: !Int} deriving (Show, Eq)

data Direction = North | East | South | West deriving(Show, Eq, Enum, Bounded)

translate :: Direction -> Position -> Position
translate West pos = pos { xPos = xPos pos -1 }
translate East pos = pos { xPos = xPos pos +1 }
translate North pos = pos { yPos = yPos pos -1 }
translate South pos = pos { yPos = yPos pos +1 }

manhattan :: Position -> Position -> Int
manhattan (Position fx fy) (Position tx ty) = abs (fx - tx) + abs(fy - ty)