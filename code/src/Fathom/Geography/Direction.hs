module Fathom.Geography.Direction (Direction(..), translate, walk, neighbours) where

import Fathom.Geography.Position
import Data.Set(Set)
import qualified Data.Set as Set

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

neighbours :: Position -> Set Position
neighbours p = Set.fromList $ fmap (flip translate p)  dirs
    where dirs = [minBound..maxBound] :: [Direction]