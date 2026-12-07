{-# LANGUAGE PatternSynonyms #-}

module Fathom.Geography.Rectangle(Rectangle,pattern Rect, mkRectangle, positionsIn, inset) where

import Fathom.Geography.Position
import Fathom.Geography.Direction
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

inset :: Int -> Rectangle -> Maybe Rectangle
inset 0 rect = Just rect
inset 1 (Rectangle origin x y) = mkRectangle insetOrigin (x-2) (y-2)
    where insetOrigin = translate East . translate South $ origin
inset n rect
    | n > 0 = inset 1 rect >>= inset (n-1)
    | otherwise = Nothing
