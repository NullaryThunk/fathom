module Fathom.Rules.Refusal(Refusal(..)) where
import Fathom.Inhabitants.Core

data Refusal =  GenericError String 
                    | Bumped
                    | InhabitantNotFound InhabitantId deriving (Show,Eq)