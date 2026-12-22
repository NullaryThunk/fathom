module Fathom.Mapping.Cell(Cell(..), Overhead(..), Feature(..), Terrain(..), floorCell, wallCell, updateFeature, closedDoorFeature) where
import Fathom.Mapping.Features.Doors

data Cell = Cell { feature :: !Feature, terrain :: !Terrain, overhead :: !Overhead } deriving (Show, Eq)

data Overhead = Ceiling
    deriving (Show, Eq)

data Feature = Empty | Wall | Doorway !Door
    deriving (Show, Eq)

data Terrain = Stone 
    deriving (Show, Eq)

wallCell :: Cell
floorCell :: Cell

wallCell    = Cell Wall Stone Ceiling
floorCell   = Cell Empty Stone Ceiling 

updateFeature :: Feature -> Cell -> Cell
updateFeature feat cell = cell { feature = feat }

closedDoorFeature :: Feature
closedDoorFeature = Doorway $ Door Closed