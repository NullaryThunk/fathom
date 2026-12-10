module Fathom.Turn(AwaitingHuman, awaitingState) where
import Fathom.Inhabitants.Core (InhabitantId (..), Brain, Inhabitant (..), Controller (..))
import Fathom.State
import qualified Data.Map as Map
import qualified Data.List as List
import Data.Ord (comparing)
import Fathom.Rules.Decider (DecideError, decide)
import Fathom.Commands
import Fathom.Rules.Evolver

data Turn = HumanTurn InhabitantId | ComputerTurn InhabitantId Brain deriving(Show, Eq)
data AwaitingHuman = AwaitingHuman FathomState InhabitantId deriving(Show, Eq)

step :: InhabitantId -> Command -> FathomState -> Either DecideError FathomState
step inhabitantId command fathom = foldl' evolve fathom <$> decide inhabitantId command fathom
        
nextTurn :: FathomState -> Maybe Turn
nextTurn f = toTurn <$> inhabitantNextToAct 
    where 
        inhabitantPairs = Map.toList $ inhabitants f
        inhabitantNextToAct = case inhabitantPairs of
            [] -> Nothing
            pairs -> Just $ List.minimumBy (comparing (\(_,  i) -> nextActionTime i)) pairs


toTurn :: (InhabitantId, Inhabitant) -> Turn
toTurn (nextId, nextInhabitant) = case controller nextInhabitant of 
        Human -> HumanTurn nextId
        (Computer brain) -> ComputerTurn nextId (brain)

awaitingState :: AwaitingHuman -> (FathomState, InhabitantId)
awaitingState (AwaitingHuman fathom inhabitantId) = (fathom, inhabitantId)             