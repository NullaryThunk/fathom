{-# OPTIONS_GHC -Wno-orphans #-}

module Fathom.Arbitrary where

import Fathom.Primitives
import Test.QuickCheck

instance Arbitrary Direction where
    arbitrary = elements [minBound .. maxBound]        

instance Arbitrary Position where
    arbitrary = do
        x <- arbitrary
        y <- arbitrary
        pure $ Position x y   