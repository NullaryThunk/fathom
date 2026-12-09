module Shell.Draw (drawGame) where

import Brick
import Fathom.Primitives
import Fathom.State
import Fathom.Mapping.Level

drawGame :: FathomState -> [Widget ()]
drawGame (FathomState pos lvl) = [drawPlayer pos, drawLevel lvl]

worldToScreenPos :: Position -> Location
worldToScreenPos (Position x y) = Location { loc = (x, y) }

drawPlayer :: Position -> Widget ()
drawPlayer pos = translateBy (worldToScreenPos pos) (str "@")

drawLevel :: Level -> Widget ()
drawLevel lvl = vBox  $  fmap str [ "########"
                        , "#      #"
                        , "#      #"
                        , "#      #"
                        , "########"]
