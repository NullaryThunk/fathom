module Fathom.Geography.Rectangle(Rectangle, mkRectangle) where

import Fathom.Primitives

data Rectangle = Rectangle { origin :: Position, width :: Int, height :: Int} deriving(Show, Eq)

mkRectangle :: Position -> Int -> Int -> Maybe Rectangle
mkRectangle origin width height = Nothing