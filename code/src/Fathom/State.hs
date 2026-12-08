module Fathom.State(FathomState(..)) where

import Fathom.Primitives
import Fathom.Mapping.Level

data FathomState = FathomState { playerPos :: !Position, level :: !Level} deriving (Show, Eq)

