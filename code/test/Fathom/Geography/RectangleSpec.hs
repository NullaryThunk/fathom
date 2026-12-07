module Fathom.Geography.RectangleSpec (spec) where

import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck ((==>))

import Fathom.Arbitrary ()
import Fathom.Geography.Rectangle
import Fathom.Primitives

spec :: Spec
spec = do
    describe "mkRectangle" $ do
        describe "examples" $ do
            it "TODO: a valid rectangle" $
                pending

            it "TODO: an invalid rectangle" $
                pending

        describe "properties" $ do
            prop "Width of 0 is Nothing" $
                \p h -> mkRectangle p 0 h `shouldBe` Nothing
            prop "Height of 0 is Nothing" $
                \p w -> mkRectangle p w 0 `shouldBe` Nothing                
