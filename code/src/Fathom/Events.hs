module Fathom.Events(Event(..)) where

import Fathom.Primitives
import Fathom.Inhabitants.Core

data Event  = InhabitantMoved InhabitantId Position 
            | InhabitantWaited InhabitantId
            deriving (Show, Eq)