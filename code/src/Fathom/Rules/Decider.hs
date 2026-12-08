module Fathom.Rules.Decider(decide, DecideError(..)) where

import Fathom.Commands
import Fathom.Events
import Fathom.Primitives
import Fathom.State

decide :: Command -> FathomState -> Either DecideError [Event]


decide (Move dir) (FathomState pos _) = Right [PlayerMoved dest]
    where dest = translate dir pos

data DecideError = GenericError String deriving (Show,Eq)