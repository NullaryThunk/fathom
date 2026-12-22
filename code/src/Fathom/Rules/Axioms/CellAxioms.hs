module Fathom.Rules.Axioms.CellAxioms(canEnter, isFloor) where
import Fathom.Inhabitants.Core
import Fathom.Mapping.Cell
import Fathom.Mapping.Features.Doors

canEnter :: Inhabitant -> Cell -> Bool
canEnter _ (Cell feat _ _) = not . blocksMovement $ feat

isFloor :: Cell -> Bool
isFloor (Cell Empty _ _) = True
isFloor _ = False

blocksMovement :: Feature -> Bool
blocksMovement f = case f of
    Empty                   -> False
    Wall                    -> True
    Doorway (Door Closed)   -> True
    Doorway (Door Opened)   -> False

