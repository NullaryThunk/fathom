module Main (main) where

import Fathom.State
import Fathom.Primitives
import Fathom.Commands
import Fathom.Rules.Evolver
import Fathom.Rules.Decider
import Fathom.Mapping.Generation
import Fathom.Geography.Rectangle
import Brick
import Control.Monad
import qualified Graphics.Vty as V
import Fathom.Mapping.Level

main :: IO ()
main = case starter of 
    Nothing -> putStrLn "Could not generate the starter level"
    Just (level, startPos) -> let shellState = ShellState FathomState { playerPos = startPos, level = level} in
        void $ defaultMain app $ shellState
        
starter :: Maybe (Level, Position)
starter = do 
    rect <- mkRectangle (Position 1 1) 9 9
    room rect
    

data ShellState = ShellState { fathom :: FathomState}

app :: App ShellState () ()
app = App   { appDraw = draw
            , appChooseCursor = chooseCursor
            , appHandleEvent = handleEvent
            , appStartEvent = startEvent
            , appAttrMap = buildAttrMap }

draw :: ShellState -> [Widget ()]
draw (ShellState ( FathomState pos _)) = [translateBy (worldToScreenPos pos)  (str "@")]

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