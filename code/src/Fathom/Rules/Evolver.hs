module Fathom.Rules.Evolver(evolve) where

import Fathom.Events
import Fathom.State
import Fathom.Inhabitants.Core

evolve :: FathomState -> Event -> FathomState

evolve fathom (InhabitantMoved i to)    = updateInhabitant (moveInhabitant to) i fathom
evolve fathom (InhabitantSpentTime i d) = updateInhabitant (spendTime d) i fathom