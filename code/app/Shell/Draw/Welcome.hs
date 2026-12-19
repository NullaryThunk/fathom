module Shell.Draw.Welcome (drawWelcome) where

import Brick
import Brick.Widgets.Center

drawWelcome :: Widget ()
drawWelcome = center $ vBox $ fmap hCenter (str "Welcome" : keyHints)


keyHints :: [Widget n]
keyHints = fmap str [ "[Enter] Begin", "[q] Quit"]
