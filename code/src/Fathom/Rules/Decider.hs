module Fathom.Rules.Decider(decide) where

import Fathom.Commands
import Fathom.Events
import Fathom.State
import Fathom.Inhabitants.Core
import Fathom.Rules.Action
import Fathom.Rules.Refusal

decide :: InhabitantId -> Command -> FathomState -> Either Refusal [Event]

decide actorId command fathom = do
    actor <- toEither (InhabitantNotFound actorId) $ inhabitant fathom actorId
    action <- resolveCommand actor command fathom
    pure $ InhabitantSpentTime actorId (actionDuration actor action) : eventsFromAction actorId action 

toEither :: b -> Maybe a -> Either b a

toEither err = maybe (Left err) Right

{-
decide actorId command fathom = case inhabitant fathom actorId of
    Nothing -> Left $ InhabitantNotFound actorId
    Just actor -> case resolveCommand actor command fathom of
        Left err -> Left err
        Right action -> Right $ spent : eventsFromAction actorId action
            where spent = InhabitantSpentTime actorId $ actionDuration actor action
-}
