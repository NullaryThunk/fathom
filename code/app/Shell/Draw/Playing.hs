module Shell.Draw.Playing (drawPlaying) where

import Brick
import Data.Maybe
import Fathom.Events
import Fathom.Turn
import Shell.Describe (describeEvent)
import Shell.Layout
import Shell.Draw.Map (drawGame)

drawPlaying :: AwaitingHuman -> [Event] -> Widget ()
drawPlaying ah evts = vBox [str "Welcome to fathom", drawGame fathom, (drawMessageBox evts)]
    where fathom = fst . awaitingState $ ah

drawMessageBox :: [Event] -> Widget ()
drawMessageBox evts = vBox $ take messageLines descriptions
    where descriptions = (fmap str . mapMaybe describeEvent) $ evts
