module Fathom.Mapping.Features.Doors(DoorStatus(..), Door(..)) where 

data Door = Door { doorStatus :: !DoorStatus } deriving (Show, Eq)

data DoorStatus = Opened | Closed deriving (Show, Eq)