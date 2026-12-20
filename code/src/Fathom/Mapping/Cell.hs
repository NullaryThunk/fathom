module Fathom.Mapping.Cell(Cell(..), Overhead(..), Feature(..), Terrain(..)) where

data Cell = Cell { feature :: !Feature, terrain :: !Terrain, overhead :: !Overhead } deriving (Show, Eq)

data Overhead = Ceiling
    deriving (Show, Eq)

data Feature = Empty | Wall
    deriving (Show, Eq)

data Terrain = Stone 
    deriving (Show, Eq)