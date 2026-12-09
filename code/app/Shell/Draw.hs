module Shell.Draw (drawGame) where

import Brick
import Fathom.Primitives
import Fathom.State

drawGame :: FathomState -> [Widget ()]
drawGame (FathomState pos _) = [translateBy (worldToScreenPos pos) (str "@")]

worldToScreenPos :: Position -> Location
worldToScreenPos (Position x y) = Location { loc = (x, y) }
