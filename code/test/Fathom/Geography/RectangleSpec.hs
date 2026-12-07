module Fathom.Geography.RectangleSpec (spec) where

import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck ((==>))
import Data.Maybe
import qualified Data.Set as Set
import Fathom.Arbitrary ()
import Fathom.Geography.Rectangle
import Fathom.Primitives

spec :: Spec
spec = do
    mkRectangleSpec
    positionsInSpec

mkRectangleSpec :: Spec
mkRectangleSpec = do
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

positionsInSpec :: Spec
positionsInSpec = do                 
    describe "properties" $ do
            prop "Set size is width * height" $
                \p w h -> w > 0 && h > 0 ==> positionsIn <$> mkRectangle p w h `shouldSatisfy` maybe False (\set -> Set.size set == w * h)
            prop "For a valid width and height, Set is never empty" $
                \p w h -> w > 0 && h > 0 ==> positionsIn <$> mkRectangle p w h `shouldSatisfy` maybe False (\set -> Set.size set > 0)