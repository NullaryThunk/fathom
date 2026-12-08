module Fathom.Geography.DirectionSpec (spec) where

import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Fathom.Geography.Position
import Fathom.Geography.Direction
import Fathom.Arbitrary ()

spec :: SpecWith ()
spec = do
    translateSpec

translateSpec :: SpecWith ()
translateSpec = describe "translate" $ do
    it "West decreases x" $
        translate West sample `shouldBe` Position {xPos = 0, yPos = 1}
    it "East increases x" $
        translate East sample `shouldBe` Position {xPos = 2, yPos = 1}
    it "North decreases y" $
        translate North sample `shouldBe` Position {xPos = 1, yPos = 0}
    it "South increases y" $
        translate South sample `shouldBe` Position {xPos = 1, yPos = 2}
    prop "Translate changes position" $
        \d p -> translate d p `shouldNotBe` p
    prop "Translated position has a distance of 1 from its original position" $
        \d p -> chebyshev p (translate d p) `shouldBe` 1
    where sample = Position 1 1
