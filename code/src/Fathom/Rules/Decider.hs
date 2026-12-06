module Fathom.Rules.Decider(decide, DecideError(..)) where

import Fathom.Commands
import Fathom.Events
import Fathom.State


decide :: Command -> FathomState -> Either DecideError [Event]
decide command state = Left $ GenericError "Hello"

data DecideError = GenericError String deriving (Show,Eq)