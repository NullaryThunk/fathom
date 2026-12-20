{-# OPTIONS_GHC -Wno-orphans #-}

module Fathom.Arbitrary() where

import Fathom.Primitives
import Test.QuickCheck
import Fathom.Geography.Rectangle (Rectangle, mkRectangle)

instance Arbitrary Direction where
    arbitrary = elements [minBound .. maxBound]        

instance Arbitrary Position where
    arbitrary = do
        x <- arbitrary
        y <- arbitrary
        pure $ Position x y  

instance Arbitrary Rectangle where
    arbitrary = (do
        origin <- arbitrary
        width <- choose (1, 20)
        height <- choose (1, 20)
        pure (origin, width, height)) `suchThatMap` \(p, w, h) -> mkRectangle p w h