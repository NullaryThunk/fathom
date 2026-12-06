module Fathom.Rules.Evolver(evolve) where

import Fathom.Events
import Fathom.State

evolve :: FathomState -> Event -> FathomState

evolve fathom (PlayerMoved moved) = fathom { playerPos = moved }  