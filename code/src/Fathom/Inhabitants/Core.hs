module Fathom.Inhabitants.Core(Inhabitant(..), Controller(..), InhabitantId(..), Brain(..), moveInhabitant, isHuman, spendTime, after) where
import Fathom.Geography.Position
import Fathom.Primitives

newtype InhabitantId = InhabitantId Int deriving (Show, Eq, Ord)

data Inhabitant = Inhabitant { controller :: !Controller, speed :: !Int, nextActionTime :: !Time, position :: !Position } deriving (Show, Eq)

data Controller  = Human | Computer Brain deriving (Show, Eq)

data Brain = Chaser deriving (Show, Eq)


moveInhabitant :: Position -> Inhabitant -> Inhabitant
moveInhabitant p i = i {position = p}

spendTime :: Duration -> Inhabitant -> Inhabitant
spendTime d i = i {nextActionTime = after d $ nextActionTime i}

after :: Duration -> Time -> Time
after (Duration d) (Time t) = Time $ d + t

isHuman :: Inhabitant -> Bool
isHuman i = controller i == Human