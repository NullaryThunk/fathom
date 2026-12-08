module Fathom.Rules.Decider(decide, DecideError(..)) where

import Fathom.Commands
import Fathom.Events
import Fathom.Primitives
import Fathom.State
import Fathom.Mapping.Level

decide :: Command -> FathomState -> Either DecideError [Event]


decide (Move dir) (FathomState pos lvl) = case tileAt dest lvl of
    Just Floor  -> Right [PlayerMoved dest]
    _           -> Left Bumped
    where dest = translate dir pos

data DecideError = GenericError String | Bumped deriving (Show,Eq)