module Fathom.State(FathomState(..), inhabitant, allInhabitants, initialiseInhabitants, updateInhabitant, occupied, humanInhabitants) where

import Fathom.Mapping.Level
import Fathom.Inhabitants.Core (InhabitantId (..), Inhabitant (..), Controller (..), Brain (Chaser), isHuman)
import Fathom.Primitives
import Data.Map ( Map ) 
import qualified Data.Map as Map
import qualified Data.List as List

data FathomState = FathomState { inhabitants :: !(Map InhabitantId Inhabitant), level :: !Level} deriving (Show, Eq)

inhabitant :: FathomState -> InhabitantId -> Maybe Inhabitant 
inhabitant (FathomState i _) inhabitantId = Map.lookup inhabitantId i

allInhabitants :: FathomState -> [Inhabitant]
allInhabitants FathomState{ inhabitants = i} = Map.elems i

initialiseInhabitants :: Position -> Map InhabitantId Inhabitant
initialiseInhabitants p = Map.fromList [
    (InhabitantId 1 , Inhabitant { controller = Human, speed = 10, nextActionTime = Time 0, position = p}),
    (InhabitantId 2 , Inhabitant { controller = Computer Chaser, speed = 10, nextActionTime = Time 0, position = (Position 5 5)})]

updateInhabitant :: (Inhabitant -> Inhabitant) -> InhabitantId -> FathomState  -> FathomState
updateInhabitant f inhabitantId fathom = fathom { inhabitants = (Map.adjust f inhabitantId $ inhabitants fathom)}

occupied :: Position -> FathomState -> Bool
occupied p fathom = List.elem p $ fmap position $ inhabitants fathom  

humanInhabitants :: FathomState -> [Inhabitant]
humanInhabitants = List.filter isHuman . allInhabitants