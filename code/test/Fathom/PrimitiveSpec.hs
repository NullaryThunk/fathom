module Fathom.PrimitiveSpec(spec) where

import Test.Hspec

import Fathom.Primitives

spec :: SpecWith ()
spec = describe "translate" $ do
    it "West decreases x" $
        (translate West Position { xPos = 1, yPos = 1}) `shouldBe` Position {xPos = 0, yPos = 1}
    it "East increases x" $
        (translate East Position { xPos = 1, yPos = 1}) `shouldBe` Position {xPos = 2, yPos = 1}
    it "North decreases y" $
        (translate North Position { xPos = 1, yPos = 1}) `shouldBe` Position {xPos = 1, yPos = 0}
    it "South increases y" $
        (translate South Position { xPos = 1, yPos = 1}) `shouldBe` Position {xPos = 1, yPos = 2}