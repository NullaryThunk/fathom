module Fathom.Mapping.Features.Doors(DoorStatus(..), Door(..)) where 

newtype Door = Door { doorStatus :: DoorStatus } deriving (Show, Eq)

data DoorStatus = Opened | Closed deriving (Show, Eq)