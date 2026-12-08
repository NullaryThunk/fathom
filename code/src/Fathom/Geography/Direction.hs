module Fathom.Geography.Direction (Direction(..), translate, walk) where

import Fathom.Geography.Position

data Direction = North | East | South | West | NorthWest | NorthEast | SouthWest | SouthEast deriving(Show, Eq, Enum, Bounded)

translate :: Direction -> Position -> Position
translate West pos = pos { xPos = xPos pos -1 }
translate East pos = pos { xPos = xPos pos +1 }
translate North pos = pos { yPos = yPos pos -1 }
translate South pos = pos { yPos = yPos pos +1 }
translate NorthWest pos = translate North . translate West $ pos
translate NorthEast pos = translate North . translate East $ pos
translate SouthWest pos = translate South . translate West $ pos
translate SouthEast pos = translate South . translate East $ pos

walk :: Position -> [Direction] -> Position
walk p ds = foldr translate p ds
