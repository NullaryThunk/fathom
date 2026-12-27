module Fathom.Rules.Decider(decide, DecideError(..)) where

import Fathom.Commands
import Fathom.Events
import Fathom.Primitives
import Fathom.State
import Fathom.Mapping.Level
import Fathom.Inhabitants.Core
import Fathom.Rules.Axioms.CellAxioms
import Fathom.Mapping.Cell
import Fathom.Mapping.Features.Doors

decide :: InhabitantId -> Command -> FathomState -> Either DecideError [Event]

decide actorId command fathom = case inhabitant fathom actorId of
    Nothing -> Left $ InhabitantNotFound actorId
    Just actor -> (spent :) <$> decideCommand actor actorId command fathom 
        where spent = InhabitantSpentTime actorId $ commandDuration actor command

decideCommand :: Inhabitant -> InhabitantId -> Command -> FathomState -> Either DecideError [Event]

decideCommand actor actorId (Move dir) fathom@(FathomState _ lvl) = case cellAt dest lvl of
        Just cell
            | canEnter actor cell -> if occupied dest fathom then Left Bumped else Right [InhabitantMoved actorId dest]
            | otherwise -> case feature cell of
                Doorway (Door Closed) -> Right [InhabitantOpenedDoor actorId dest]
                _ -> Left Bumped
        _   -> Left Bumped
                
        where dest = translate dir $ position actor

decideCommand _ _ Wait _ = Right []

data DecideError =  GenericError String 
                    | Bumped
                    | InhabitantNotFound InhabitantId deriving (Show,Eq)

commandDuration :: Inhabitant -> Command -> Duration
commandDuration _ c = case c of
    Wait -> Duration 10
    Move _-> Duration 20

