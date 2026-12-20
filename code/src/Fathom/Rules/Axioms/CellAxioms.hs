module Fathom.Rules.Axioms.CellAxioms(canEnter, isFloor) where
import Fathom.Inhabitants.Core
import Fathom.Mapping.Cell

canEnter :: Inhabitant -> Cell -> Bool
canEnter _ c = isFloor c 

isFloor :: Cell -> Bool
isFloor (Cell Empty _ _) = True
isFloor _ = False