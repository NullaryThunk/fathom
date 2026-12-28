module Fathom.Rules.Refusal(Refusal(..)) where
import Fathom.Inhabitants.Core
import Fathom.Geography.Position

data Refusal =  GenericError String 
                    | Bumped
                    | InhabitantNotFound InhabitantId 
                    | InhabitantFailedToCloseDoor InhabitantId Position deriving (Show,Eq)