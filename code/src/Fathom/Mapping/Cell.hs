module Fathom.Mapping.Cell(Cell(..), Overhead(..), Feature(..), Terrain(..), floorCell, wallCell) where
import Fathom.Mapping.Features.Doors

data Cell = Cell { feature :: !Feature, terrain :: !Terrain, overhead :: !Overhead } deriving (Show, Eq)

data Overhead = Ceiling
    deriving (Show, Eq)

data Feature = Empty | Wall | Door !Door
    deriving (Show, Eq)

data Terrain = Stone 
    deriving (Show, Eq)

wallCell :: Cell
floorCell :: Cell

wallCell    = Cell Wall Stone Ceiling
floorCell   = Cell Empty Stone Ceiling   