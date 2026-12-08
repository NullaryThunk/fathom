

module Fathom.PrimitiveSpec(spec) where

import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck((==>), choose, forAll)
import Fathom.Primitives
import Fathom.Arbitrary()

spec :: SpecWith ()
spec = do
    translateSpec
    manhattanDistSpec
    chebyshevDistSpec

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


manhattanDistSpec :: SpecWith ()
manhattanDistSpec = describe "manhattan distance" $ do
    prop "Manhattan distance is not negative" $
        \f t -> manhattan f t `shouldSatisfy` (>= 0)
    prop "Manhattan distance to self is 0" $
        \f -> manhattan f f `shouldBe` 0
    prop "Manhattan distance to other is never 0" $
        \f t-> f /= t ==> manhattan f t `shouldSatisfy` (/= 0)
    prop "Manhattan distance is symmetrical" $
        \f t -> manhattan f t `shouldBe` manhattan t f
    prop "Manhattan: Direct route is never slower than a detour" $
        \a b c -> manhattan a c `shouldSatisfy` (<= manhattan a b + manhattan b c)
    it "Distance From 1,2 to 2,2 is 1" $
        manhattan (Position 1 2) (Position 2 2) `shouldBe` 1
    it "Distance From 0,0 to 3,4 is 7" $
        manhattan (Position 0 0) (Position 3 4) `shouldBe` 7

chebyshevDistSpec :: SpecWith ()
chebyshevDistSpec = describe "chebyshev distance" $ do
    describe "properties" $ do
        prop "Chebyshev distance is not negative" $
            \f t -> chebyshev f t `shouldSatisfy` (>= 0)
        prop "Chebyshev distance to self is 0" $
            \f -> chebyshev f f `shouldBe` 0
        prop "Chebyshev distance to other is never 0" $
            \f t -> f /= t ==> chebyshev f t `shouldSatisfy` (/= 0)
        prop "Chebyshev distance is symmetrical" $
            \f t -> chebyshev f t `shouldBe` chebyshev t f
        prop "Chebyshev: Direct route is never slower than a detour" $
            \a b c -> chebyshev a c `shouldSatisfy` (<= chebyshev a b + chebyshev b c)
        prop "Chebyshev: every step in any direction is distance 1" $
            \p d -> chebyshev p (translate d p)  `shouldBe` 1
        prop "chebyshev <= manhattan <= 2 * chebyshev" $
            \f t -> chebyshev f t `shouldSatisfy` (\c -> let m = manhattan f t in c <= m && m <= c * 2)
        prop "Moving in the same distance multiple times increases the distance appropriately" $
            \f d -> forAll (choose (1, 10)) $ \n ->
                        let ds = replicate n d in
                        chebyshev f (walk f ds) `shouldBe` n
        prop "Chebyshev distance after multiple steps is lesser or equal to the number of steps taken" $
            \f ds -> chebyshev f (walk f ds) `shouldSatisfy` (<= length ds)
        prop "Chebyshev distance after multiple steps is never less than the gap in X" $
            \f ds ->    
                let t = walk f ds in
                chebyshev f t `shouldSatisfy` (>= abs((xPos f) - (xPos t)) )            

        prop "Chebyshev distance after multiple steps is never less than the gap in Y" $
            \f ds ->    
                let t = walk f ds in
                chebyshev f t `shouldSatisfy` (>= abs((yPos f) - (yPos t)) )                            