module Main (main) where

import Fathom.State
import Fathom.Primitives
import Fathom.Commands
import Fathom.Rules.Evolver
import Fathom.Rules.Decider
import Brick
import Control.Monad
import qualified Graphics.Vty as V

main :: IO ()
main = void $ defaultMain app shellState
    where shellState = ShellState FathomState { playerPos = Position {xPos = 5, yPos = 4 }}


data ShellState = ShellState { fathom :: FathomState}

app :: App ShellState () ()
app = App   { appDraw = draw
            , appChooseCursor = chooseCursor
            , appHandleEvent = handleEvent
            , appStartEvent = startEvent
            , appAttrMap = buildAttrMap }

draw :: ShellState -> [Widget ()]
draw (ShellState ( FathomState ( pos ))) = [translateBy (worldToScreenPos pos)  (str "@")]

worldToScreenPos :: Position -> Location
worldToScreenPos (Position x y) = Location { loc = (x, y) }


chooseCursor :: ShellState -> [CursorLocation ()] -> Maybe (CursorLocation ())
chooseCursor _ [] = Nothing
chooseCursor _ (l:_) = Just l

handleEvent :: BrickEvent () () -> EventM () ShellState ()
handleEvent (VtyEvent (V.EvKey (V.KChar 'q') [])) = halt
handleEvent (VtyEvent (V.EvKey V.KUp [])) = tryCommand $ Move North
handleEvent (VtyEvent (V.EvKey V.KDown [])) = tryCommand $ Move South
handleEvent (VtyEvent (V.EvKey V.KLeft [])) = tryCommand $ Move West
handleEvent (VtyEvent (V.EvKey V.KRight [])) = tryCommand $ Move East
    
handleEvent _ = pure ()


tryCommand :: Command -> EventM () ShellState ()
tryCommand command = do
    f <- gets fathom
    case decide (command) f of
        Left _ -> pure ()
        Right events -> modify (updateFathom (\fstate -> foldl' evolve fstate events))

startEvent :: EventM () ShellState ()
startEvent = pure ()

buildAttrMap :: ShellState -> AttrMap
buildAttrMap _ = attrMap V.defAttr []

updateFathom :: (FathomState -> FathomState) -> ShellState -> ShellState
updateFathom f s = s { fathom = f $ fathom s }