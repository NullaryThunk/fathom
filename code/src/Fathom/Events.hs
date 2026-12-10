module Fathom.Events(Event(..)) where

import Fathom.Primitives
import Fathom.Inhabitants.Core

data Event  = InhabitantMoved InhabitantId Position 
            | InhabitantSpentTime InhabitantId Duration
            deriving (Show, Eq)