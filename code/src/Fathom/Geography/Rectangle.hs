{-# LANGUAGE PatternSynonyms #-}

module Fathom.Geography.Rectangle(Rectangle,pattern Rect, mkRectangle, positionsIn) where

import Fathom.Geography.Position
import Data.Set(Set)
import qualified Data.Set as Set

data Rectangle = Rectangle Position Int Int deriving(Show, Eq)

mkRectangle :: Position -> Int -> Int -> Maybe Rectangle
mkRectangle origin width height
    | width <= 0 || height <= 0   = Nothing
    | otherwise                   = Just $ Rectangle origin width height

{-# COMPLETE Rect #-}
pattern Rect :: Position -> Int -> Int -> Rectangle
pattern Rect o w h <- Rectangle o w h

positionsIn :: Rectangle -> Set Position
positionsIn (Rectangle (Position oX oY) width height) =  Set.fromList [ Position x y | x <- [oX .. oX + width - 1 ], y <- [oY .. oY + height - 1]]