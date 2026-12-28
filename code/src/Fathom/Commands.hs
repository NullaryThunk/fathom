module Fathom.Commands(Command(..)) where

import Fathom.Primitives

data Command    = Move Direction 
                | Wait
                | Close Direction
                deriving (Show, Eq)