

module Fathom.PrimitiveSpec(spec) where

import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck((==>))
import Fathom.Primitives
import Fathom.Arbitrary()

spec :: SpecWith ()
spec = do
    translateSpec
    manhattanDistSpec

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
        \d p -> manhattan p (translate d p) `shouldBe` 1
    where sample = Position 1 1


manhattanDistSpec :: SpecWith ()
manhattanDistSpec = describe "manhattan distance" $ do
    prop "Distance is not negative" $
        \f t -> manhattan f t `shouldSatisfy` (>= 0)
    prop "Distance to self is 0" $
        \f -> manhattan f f `shouldBe` 0
    prop "Distance to other is never 0" $
        \f t-> f /= t ==> manhattan f t `shouldSatisfy` (> 0)
    prop "Distance is symmetrical" $
        \f t -> manhattan f t `shouldBe` manhattan t f
    prop "Direct route is never slower than a detour" $
        \a b c -> manhattan a c `shouldSatisfy` (<= manhattan a b + manhattan b c)
    it "Distance From 1,2 to 2,2 is 1" $
        manhattan (Position 1 2) (Position 2 2) `shouldBe` 1
    it "Distance From 0,0 to 3,4 is 7" $
        manhattan (Position 0 0) (Position 3 4) `shouldBe` 7

    