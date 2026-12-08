module Fathom.Mapping.LevelSpec (spec) where

import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import qualified Data.Set as Set
import Fathom.Arbitrary ()
import Fathom.Geography.Position
import Fathom.Geography.Direction

import Fathom.Mapping.Level
import Data.Maybe (isJust)

spec :: SpecWith ()
spec = do
    fromFloorSpec

fromFloorSpec :: SpecWith ()
fromFloorSpec = describe "fromFloor" $ do
    describe "examples" $ do
        it "An empty floor set gives Nothing" $
            (fromFloor Set.empty) `shouldBe` Nothing
        it "A non empty set gives Just" $
            (fromFloor $ Set.fromList [ Position 1 1 ]) `shouldSatisfy` isJust

    describe "properties" $ do
        prop "Every floor position is a Floor tile in the level" $
            \floors -> do 
                level <- fromFloor floors
                pure (all (\p -> tileAt p level == Just Floor) floors)
                

        prop "Every neighbour of every floor position has some tile (the floor is sealed)" $
            \floors -> do
                level <- fromFloor floors
                pure (all (\p -> isJust $ tileAt p level ) (foldMap neighbours floors))  
