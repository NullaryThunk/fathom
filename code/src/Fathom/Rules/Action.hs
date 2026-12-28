module Fathom.Rules.Action(Action (..), resolveCommand, actionDuration, eventsFromAction) where
import Fathom.Geography.Position
import Fathom.Inhabitants.Core
import qualified Fathom.Commands as Commands
import Fathom.State
import Fathom.Commands (Command)
import Fathom.Mapping.Level
import Fathom.Rules.Axioms.CellAxioms
import Fathom.Rules.Refusal
import Fathom.Geography.Direction
import Fathom.Primitives
import Fathom.Events

data Action = TakeStep  Position
            | OpenDoor  Position
            | CloseDoor Position
            | Wait deriving (Show, Eq)

resolveCommand :: Inhabitant -> Command -> FathomState -> InhabitantId -> Either Refusal Action

resolveCommand actor cmd fathom@(FathomState _ lvl) inhabitantId = case cmd of
    Commands.Move dir -> case cellAt dest lvl of
        Just cell
            |canEnter actor cell    ->  bumpIfOccupied dest fathom $ TakeStep dest
            |canOpen actor cell     ->  Right $ OpenDoor dest
            
            |otherwise              ->  Left Bumped
        _   -> Left Bumped
        where dest = translate dir $ position actor

    Commands.Close dir -> case cellAt dest lvl of
        Just cell 
            |canClose actor cell -> refuseIfOccupied failure dest fathom $ CloseDoor dest
            |otherwise -> Left $ failure
        _   -> Left $ failure
        where   failure = (InhabitantFailedToCloseDoor inhabitantId ) dest
                dest = translate dir $ position actor

    Commands.Wait -> Right Wait 

actionDuration :: Inhabitant -> Action -> Duration
actionDuration _ action = Duration $ case action of
    Wait -> 10
    OpenDoor _ -> 20
    CloseDoor _ -> 20
    TakeStep _-> 15


refuseIfOccupied :: Refusal -> Position -> FathomState -> Action -> Either Refusal Action
refuseIfOccupied r d f a = if occupied d f then Left r else Right a
bumpIfOccupied :: Position -> FathomState -> Action -> Either Refusal Action
bumpIfOccupied = refuseIfOccupied Bumped

eventsFromAction :: InhabitantId -> Action -> [Event]
eventsFromAction actorId action = case action of
    Wait -> []
    OpenDoor doorPos -> [InhabitantOpenedDoor actorId doorPos]
    TakeStep newPos -> [InhabitantMoved actorId newPos]
    CloseDoor closePos -> [InhabitantClosedDoor actorId closePos]