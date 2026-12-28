module Fathom.Rules.Evolver(evolve) where

import Fathom.Events
import Fathom.State
import Fathom.Inhabitants.Core
import Fathom.Mapping.Cell
import Fathom.Mapping.Level

evolve :: FathomState -> Event -> FathomState

evolve fathom (InhabitantMoved i to)    = updateInhabitant (moveInhabitant to) i fathom
evolve fathom (InhabitantSpentTime i d) = updateInhabitant (spendTime d) i fathom
evolve f@(FathomState _ lvl) (InhabitantOpenedDoor _ p)= updateLevel f $ updateCell (updateFeature openDoor) p lvl
evolve f@(FathomState _ lvl) (InhabitantClosedDoor _ p)= updateLevel f $ updateCell (updateFeature closedDoor) p lvl