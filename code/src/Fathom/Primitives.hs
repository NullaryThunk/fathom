module Fathom.Primitives (Position(..), Direction(..), translate, manhattan, chebyshev, walk, Duration (..), Time (..)) where

import Fathom.Geography.Position
import Fathom.Geography.Direction

newtype Time = Time Int deriving (Show, Eq, Ord)
newtype Duration = Duration Int deriving(Show, Eq, Ord)