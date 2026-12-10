module Fathom.Rules.Decider(decide, DecideError(..)) where

import Fathom.Commands
import Fathom.Events
import Fathom.Primitives
import Fathom.State
import Fathom.Mapping.Level
import Fathom.Inhabitants.Core

decide :: InhabitantId -> Command -> FathomState -> Either DecideError [Event]


decide actorId (Move dir) fathom@(FathomState _ lvl) = case inhabitant fathom actorId of
    Nothing     -> Left $ InhabitantNotFound actorId
    Just actor  -> let dest = translate dir $ position actor in
        case tileAt dest lvl of
            Just Floor  ->  Right [InhabitantMoved actorId dest]
            _           ->  Left Bumped

decide actorId Wait fathom = case inhabitant fathom actorId of 
    Nothing     -> Left $ InhabitantNotFound actorId
    Just _  -> Right [InhabitantWaited actorId]       

data DecideError =  GenericError String 
                    | Bumped 
                    | InhabitantNotFound InhabitantId deriving (Show,Eq)