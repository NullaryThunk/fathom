module Fathom.Rules.Action() where
import Fathom.Geography.Position
import Fathom.Inhabitants.Core
import qualified Fathom.Commands as Commands
import Fathom.State
import Fathom.Mapping.Cell
import Fathom.Mapping.Features.Doors
import Fathom.Rules.Decider
import Fathom.Commands (Command)
import Fathom.Mapping.Level
import Fathom.Rules.Axioms.CellAxioms
import Fathom.Geography.Direction

data Action = Move Position
            | OpenDoor Position
            | Wait deriving (Show, Eq)


resolveCommand :: Inhabitant -> Command -> FathomState -> Either DecideError Action


resolveCommand actor cmd fathom@(FathomState _ lvl) = case cmd of
    Commands.Move dir -> case cellAt dest lvl of
        Just cell
            |canEnter actor cell -> if occupied dest fathom then Left Bumped else Right $ Move dest
            |otherwise -> case feature cell of
                Doorway (Door Closed) -> Right $ OpenDoor dest
                _ -> Left Bumped
        _   -> Left Bumped                
        where dest = translate dir $ position actor
    
    Commands.Wait -> Right Wait 
