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

data Action = TakeStep Position
            | OpenDoor Position
            | Wait deriving (Show, Eq)

resolveCommand :: Inhabitant -> Command -> FathomState -> Either Refusal Action

resolveCommand actor cmd fathom@(FathomState _ lvl) = case cmd of
    Commands.Move dir -> case cellAt dest lvl of
        Just cell
            |canEnter actor cell -> if occupied dest fathom then Left Bumped else Right $ TakeStep dest
            |canOpen actor cell ->  Right $ OpenDoor dest
            |otherwise ->          Left Bumped
        _   -> Left Bumped
        where dest = translate dir $ position actor
    
    Commands.Wait -> Right Wait 

actionDuration :: Inhabitant -> Action -> Duration
actionDuration _ action = Duration $ case action of
    Wait -> 10
    OpenDoor _ -> 20
    TakeStep _-> 15


eventsFromAction :: InhabitantId -> Action -> [Event]
eventsFromAction actorId action = case action of
    Wait -> []
    OpenDoor doorPos -> [InhabitantOpenedDoor actorId doorPos]
    TakeStep newPos -> [InhabitantMoved actorId newPos]