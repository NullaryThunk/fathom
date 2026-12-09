module Fathom.Rules.Evolver(evolve) where

import Fathom.Events
import Fathom.State
import Fathom.Inhabitants.Core

evolve :: FathomState -> Event -> FathomState

evolve fathom (InhabitantMoved id to) = updateInhabitant fathom id (\i -> i { position = to})