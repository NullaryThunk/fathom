{-# LANGUAGE PatternSynonyms #-}

module Fathom.Geography.Rectangle(Rectangle,pattern Rect, mkRectangle) where

import Fathom.Primitives

data Rectangle = Rectangle { origin :: Position, width :: Int, height :: Int} deriving(Show, Eq)

mkRectangle :: Position -> Int -> Int -> Maybe Rectangle
mkRectangle origin 0 height     = Nothing
mkRectangle origin width 0      = Nothing
mkRectangle origin width height = Just $ Rectangle origin width height

{-# COMPLETE Rect #-}
pattern Rect :: Position -> Int -> Int -> Rectangle
pattern Rect o w h <- Rectangle o w h