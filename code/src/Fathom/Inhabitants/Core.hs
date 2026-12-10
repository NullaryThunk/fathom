module Fathom.Inhabitants.Core(Inhabitant(..), Controller(..), InhabitantId(..), Brain(..), moveInhabitant, isHuman) where
import Fathom.Geography.Position

newtype InhabitantId = InhabitantId Int deriving (Show, Eq, Ord)

data Inhabitant = Inhabitant { controller :: !Controller, speed :: !Int, nextActionTime :: !Int, position :: !Position } deriving (Show, Eq)

data Controller  = Human | Computer Brain deriving (Show, Eq)

data Brain = Chaser deriving (Show, Eq)


moveInhabitant :: Position -> Inhabitant -> Inhabitant
moveInhabitant p i = i {position = p}

isHuman :: Inhabitant -> Bool
isHuman i = controller i == Human