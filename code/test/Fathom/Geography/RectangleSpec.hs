module Fathom.Geography.RectangleSpec (spec) where

import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck ((==>))
import Data.Maybe
import Fathom.Arbitrary ()
import Fathom.Geography.Rectangle
import Fathom.Primitives

spec :: Spec
spec = do
    describe "mkRectangle" $ do
        describe "examples" $ do
            it "a valid rectangle returns just" $
                 mkRectangle (Position 0 0) 5 5 `shouldSatisfy` isJust
                    

            it "TODO: an invalid rectangle" $
                pending

        describe "properties" $ do
            prop "Width of 0 or less is Nothing" $
                \p w h ->  w <= 0 ==> mkRectangle p w h `shouldBe` Nothing
            prop "Height of 0 or less is Nothing" $
                \p w h -> h <= 0 ==> mkRectangle p w h `shouldBe` Nothing         
            prop "Width matches input" $
                \p w h -> w > 0 && h > 0 ==> mkRectangle p w h `shouldSatisfy` maybe False (\(Rect _ rw _) -> rw == w)                     
            prop "Height matches input" $
                \p w h -> w > 0 && h > 0 ==> mkRectangle p w h `shouldSatisfy` maybe False (\(Rect _ _ rh) -> rh == h)                     
            prop "Origin matches input" $
                \p w h -> w > 0 && h >0 ==> mkRectangle p w h `shouldSatisfy` maybe False (\(Rect ro _ _) -> ro == p)                                     