{-# LANGUAGE PatternSynonyms #-}

module Fathom.Geography.Rectangle(Rectangle,pattern Rect, mkRectangle) where

import Fathom.Primitives

data Rectangle = Rectangle Position Int Int deriving(Show, Eq)

mkRectangle :: Position -> Int -> Int -> Maybe Rectangle
mkRectangle origin width height
    | width <= 0 || height <= 0   = Nothing
    | otherwise                   = Just $ Rectangle origin width height

{-# COMPLETE Rect #-}
pattern Rect :: Position -> Int -> Int -> Rectangle
pattern Rect o w h <- Rectangle o w h