module Fathom.Geography.RectangleSpec (spec) where

import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck ((==>), choose, forAll)
import Data.Maybe
import qualified Data.Set as Set
import Fathom.Arbitrary ()
import Fathom.Geography.Rectangle
import Fathom.Primitives

spec :: Spec
spec = do
    mkRectangleSpec
    positionsInSpec
    insetSpec

mkRectangleSpec :: Spec
mkRectangleSpec = do
    describe "mkRectangle" $ do
        describe "examples" $ do
            it "a valid rectangle returns just" $
                 mkRectangle (Position 0 0) 5 5 `shouldSatisfy` isJust
                    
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
    describe "positionsIn" $ do                 
        describe "properties" $ do
                prop "Set size is width * height" $
                    \p w h -> w > 0 && h > 0 ==> positionsIn <$> mkRectangle p w h `shouldSatisfy` maybe False (\set -> Set.size set == w * h)
                prop "Set contains origin" $
                    \p w h -> w > 0 && h > 0 ==> positionsIn <$> mkRectangle p w h `shouldSatisfy` maybe False (\set -> Set.member p set)
                prop "All positions within correct manhattan distance of origin" $
                    \p w h -> w > 0 && h > 0 ==> positionsIn <$> mkRectangle p w h `shouldSatisfy` maybe False (all (\e -> manhattan p e <= (w -1) + (h -1))) 
                prop "All X positions within correct distance of origin." $
                    \p@(Position oX _) w h -> w > 0 && h > 0 ==> positionsIn <$> mkRectangle p w h `shouldSatisfy` maybe False (all (\(Position x _) -> oX <= x && x < oX + w )) 
                prop "All Y positions within correct distance of origin." $
                    \p@(Position _ oY) w h -> w > 0 && h > 0 ==> positionsIn <$> mkRectangle p w h `shouldSatisfy` maybe False (all (\(Position _ y) -> oY <= y && y < oY + h ))

insetSpec :: Spec
insetSpec = do
    describe "inset" $ do
        describe "properties" $ do
            prop "Inset rectangles are a subset of their parent" $
                \rect@(Rect _ width height) ->
                    let side = min width height
                        maxN = (side - 1) `div` 2
                    in forAll (choose (0, maxN)) $ \n ->
                        positionsIn <$> inset n rect `shouldSatisfy` maybe False (\result -> Set.isSubsetOf result (positionsIn rect))
            prop "Insets with N larger than maximum are nothing" $
                \rect@(Rect _ width height) ->
                    let side = min width height
                        maxN = (side - 1) `div` 2
                    in forAll (choose (maxN+1, maxN+10)) $ \n ->
                        positionsIn <$> inset n rect `shouldSatisfy` isNothing