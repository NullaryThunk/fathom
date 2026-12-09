module Fathom.Turn(AwaitingHuman, awaitingState) where
import Fathom.Inhabitants.Core (InhabitantId (..), Brain, Inhabitant (..), Controller (..))
import Fathom.State
import qualified Data.Map as Map
import qualified Data.List as List
import Data.Ord (comparing)

data Turn = HumanTurn InhabitantId | ComputerTurn InhabitantId Brain deriving(Show, Eq)
data AwaitingHuman = AwaitingHuman FathomState InhabitantId deriving(Show, Eq)

nextTurn :: FathomState -> Maybe Turn
nextTurn f = case inhabitantNextToAct of 
    Nothing -> Nothing
    Just (nextInhabitantId, nextInhabitant) -> Just $ case controller nextInhabitant of 
        Human -> HumanTurn nextInhabitantId
        (Computer brain) -> ComputerTurn nextInhabitantId (brain)
    where 
        inhabitantPairs = Map.toList $ inhabitants f
        inhabitantNextToAct = case inhabitantPairs of
            [] -> Nothing
            pairs -> Just $ List.minimumBy (comparing (\(_,  i) -> nextActionTime i)) pairs


awaitingState :: AwaitingHuman -> (FathomState, InhabitantId)
awaitingState (AwaitingHuman fathom inhabitantId) = (fathom, inhabitantId)             