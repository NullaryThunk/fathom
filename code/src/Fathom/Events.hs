module Fathom.Events(Event(..)) where

import Fathom.Primitives

data Event = PlayerMoved Position deriving (Show, Eq)