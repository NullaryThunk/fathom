module Fathom.State(FathomState(..), inhabitant, allInhabitants, initialiseInhabitants, updateInhabitant) where

import Fathom.Mapping.Level
import Fathom.Inhabitants.Core (InhabitantId (..), Inhabitant (..), Controller (..))
import Fathom.Primitives
import Data.Map ( Map ) 
import qualified Data.Map as Map

data FathomState = FathomState { inhabitants :: !(Map InhabitantId Inhabitant), level :: !Level} deriving (Show, Eq)

inhabitant :: FathomState -> InhabitantId -> Maybe Inhabitant 
inhabitant (FathomState i _) inhabitantId = Map.lookup inhabitantId i

allInhabitants :: FathomState -> [Inhabitant]
allInhabitants FathomState{ inhabitants = i} = Map.elems i

initialiseInhabitants :: Position -> Map InhabitantId Inhabitant
initialiseInhabitants p = Map.fromList [(InhabitantId 1 , Inhabitant { controller = Human, speed = 10, nextActionTime = Time 0, position = p})]

updateInhabitant :: (Inhabitant -> Inhabitant) -> InhabitantId -> FathomState  -> FathomState
updateInhabitant f inhabitantId fathom = fathom { inhabitants = (Map.adjust f inhabitantId $ inhabitants fathom)}

