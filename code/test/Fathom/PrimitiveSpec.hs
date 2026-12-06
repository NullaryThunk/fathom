

module Fathom.PrimitiveSpec(spec) where

import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Fathom.Primitives
import Fathom.Arbitrary()

spec :: SpecWith ()
spec = do
    translateSpec
    manhattanDistSpec

translateSpec :: SpecWith ()
translateSpec = describe "translate" $ do
    it "West decreases x" $
        (translate West sample) `shouldBe` Position {xPos = 0, yPos = 1}
    it "East increases x" $
        (translate East sample) `shouldBe` Position {xPos = 2, yPos = 1}
    it "North decreases y" $
        (translate North sample ) `shouldBe` Position {xPos = 1, yPos = 0}
    it "South increases y" $
        (translate South sample) `shouldBe` Position {xPos = 1, yPos = 2}
    prop "Translate changes position" $
        \d p -> translate d p `shouldNotBe` p
    where sample = Position 1 1

manhattanDistSpec :: SpecWith ()
manhattanDistSpec = describe "manhattan distance" $ do
    prop "Distance is not negative" $
        \f t -> manhattan f t `shouldSatisfy` (>= 0)
    prop "Distance to self is 0" $
        \f -> manhattan f f `shouldBe` 0
    