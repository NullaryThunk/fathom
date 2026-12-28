module Shell.Draw (drawScreen) where

import Brick (Widget)
import qualified Data.List as List
import Shell.State
import Shell.Layout
import Shell.Draw.MinimumSize (requireSize)
import Shell.Draw.Welcome (drawWelcome)
import Shell.Draw.Playing (drawPlaying)

drawScreen :: ShellState -> [Widget ()]
drawScreen = List.singleton . fixedRequiredSize . drawShell
    where fixedRequiredSize = requireSize minimumTerminalWidth minimumTerminalHeight

drawShell :: ShellState -> Widget ()
drawShell Welcome = drawWelcome
drawShell (Playing ah evts _) = drawPlaying ah evts