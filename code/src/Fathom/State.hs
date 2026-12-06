module Fathom.State(FathomState(..)) where

import Fathom.Primitives

data FathomState = FathomState { playerPos :: !Position} deriving (Show, Eq)

