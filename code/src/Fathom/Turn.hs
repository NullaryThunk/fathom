module Fathom.Turn(AwaitingHuman, awaitingState, runUntilHuman, act) where
import Fathom.Inhabitants.Core (InhabitantId (..), Brain, Inhabitant (..), Controller (..), isHuman)
import Fathom.State
import qualified Data.Map as Map
import qualified Data.List as List
import Data.Ord (comparing)
import Fathom.Rules.Decider (DecideError, decide)
import Fathom.Commands
import Fathom.Rules.Evolver
import Fathom.Inhabitants.Brains
import Fathom.Events

data Turn = HumanTurn InhabitantId | ComputerTurn InhabitantId Brain deriving(Show, Eq)
data AwaitingHuman = AwaitingHuman FathomState InhabitantId deriving(Show, Eq)

act :: Command -> AwaitingHuman -> Maybe AwaitingHuman
act command ah@(AwaitingHuman fathom actorId) = case step actorId command fathom of
    Left _ -> Just ah
    Right (events, nextFathom) -> runUntilHuman nextFathom

runUntilHuman :: FathomState -> Maybe AwaitingHuman
runUntilHuman fathom = if all (not . isHuman) (allInhabitants fathom) then Nothing else 
        case nextTurn fathom of 
            Just (HumanTurn humanId) -> Just $ AwaitingHuman fathom humanId
            Just (ComputerTurn computerId brain) -> 
                case step computerId computerCommand fathom of
                    Right (events, nextFathom) -> runUntilHuman nextFathom
                    Left _ -> case step computerId Wait fathom of
                        Right (events, waitedFathom) -> runUntilHuman waitedFathom
                        Left _ -> Nothing
                where computerCommand = think brain computerId fathom
            Nothing -> Nothing


step :: InhabitantId -> Command -> FathomState -> Either DecideError ([Event],FathomState)
step inhabitantId command fathom = case decide inhabitantId command fathom  of
    Left decideError -> Left decideError
    Right events -> Right (events, foldl' evolve fathom events)
        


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