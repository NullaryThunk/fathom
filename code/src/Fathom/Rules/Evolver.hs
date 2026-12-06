module Fathom.Rules.Evolver() where

import Fathom.Events
import Fathom.State

evolve :: Event -> FathomState -> FathomState

evolve _ s = s