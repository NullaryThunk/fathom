module Fathom.Commands(Command(..)) where

import Fathom.Primitives

data Command    = Move Direction 
                | Wait 
                deriving (Show, Eq)