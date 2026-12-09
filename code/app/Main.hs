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
import Shell.Draw
import Fathom.Inhabitants.Core


main :: IO ()
main = case starter of 
    Nothing -> putStrLn "Could not generate the starter level"
    Just (lvl, startPos) -> let shellState = ShellState FathomState { inhabitants = initialiseInhabitants startPos, level = lvl} in
        void $ defaultMain app $ shellState
        

starter :: Maybe (Level, Position)
starter = do 
    rect <- mkRectangle (Position 1 1) 9 9
    room rect

data ShellState = ShellState { fathom :: FathomState}

app :: App ShellState () ()
app = App   { appDraw = drawGame . fathom
            , appChooseCursor = chooseCursor
            , appHandleEvent = handleEvent
            , appStartEvent = startEvent
            , appAttrMap = buildAttrMap }

chooseCursor :: ShellState -> [CursorLocation ()] -> Maybe (CursorLocation ())
chooseCursor _ [] = Nothing
chooseCursor _ (l:_) = Just l

handleEvent :: BrickEvent () () -> EventM () ShellState ()
handleEvent (VtyEvent (V.EvKey (V.KChar 'q') [])) = halt
handleEvent (VtyEvent (V.EvKey V.KUp []))       = tryCommand (InhabitantId 1) $ Move North
handleEvent (VtyEvent (V.EvKey V.KDown []))     = tryCommand (InhabitantId 1) $ Move South
handleEvent (VtyEvent (V.EvKey V.KLeft []))     = tryCommand (InhabitantId 1) $ Move West
handleEvent (VtyEvent (V.EvKey V.KRight []))    = tryCommand (InhabitantId 1) $ Move East
    
handleEvent _ = pure ()


tryCommand :: InhabitantId -> Command -> EventM () ShellState ()
tryCommand actorId command = do
    f <- gets fathom
    case decide actorId command f of
        Left _ -> pure ()
        Right events -> modify (updateFathom (\fstate -> foldl' evolve fstate events))

startEvent :: EventM () ShellState ()
startEvent = pure ()

buildAttrMap :: ShellState -> AttrMap
buildAttrMap _ = attrMap V.defAttr []

updateFathom :: (FathomState -> FathomState) -> ShellState -> ShellState
updateFathom f s = s { fathom = f $ fathom s }