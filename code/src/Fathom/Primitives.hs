module Fathom.Primitives (Position(..), Direction(..), translate, manhattan, chebyshev, walk, Duration (..), Time (..), after) where

import Fathom.Geography.Position
import Fathom.Geography.Direction

newtype Time = Time Int deriving (Show, Eq, Ord)
newtype Duration = Duration Int deriving(Show, Eq, Ord)

after :: Duration -> Time -> Time
after (Duration d) (Time t) = Time $ d + t
