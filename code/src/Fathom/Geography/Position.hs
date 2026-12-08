module Fathom.Geography.Position (Position(..), manhattan, chebyshev, dx, dy) where

data Position = Position { xPos :: !Int, yPos :: !Int} deriving (Show, Eq, Ord)

manhattan :: Position -> Position -> Int
manhattan (Position fx fy) (Position tx ty) = abs (fx - tx) + abs(fy - ty)

chebyshev :: Position -> Position -> Int
chebyshev f t = max diffX diffY
        where (diffX, diffY) = diff f t


diff :: Position -> Position -> (Int, Int)
diff f t = (dx f t, dy f t)

dx :: Position -> Position -> Int
dx (Position x1 _) (Position x2 _) = abs (x1 - x2)

dy :: Position -> Position -> Int
dy (Position _ y1) (Position _ y2) = abs (y1 - y2)

