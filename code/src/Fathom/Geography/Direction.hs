module Fathom.Geography.Direction (Direction(..), translate) where

import Fathom.Geography.Position

data Direction = North | East | South | West deriving(Show, Eq, Enum, Bounded)

translate :: Direction -> Position -> Position
translate West pos = pos { xPos = xPos pos -1 }
translate East pos = pos { xPos = xPos pos +1 }
translate North pos = pos { yPos = yPos pos -1 }
translate South pos = pos { yPos = yPos pos +1 }
