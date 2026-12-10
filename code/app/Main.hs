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
import Fathom.Turn

main :: IO ()
main = case starter of 
    Nothing -> putStrLn "Could not generate the starter level"
    Just (lvl, startPos) -> 
        let
            initialState = FathomState { inhabitants = initialiseInhabitants startPos, level = lvl}
            mAwaiting = runUntilHuman initialState 
        in case mAwaiting of
            Nothing -> putStrLn "Could not find a human controlled inhabitant in the game."        
            Just ah -> void $ defaultMain app $ (ShellState ah)
        
starter :: Maybe (Level, Position)
starter = do 
    rect <- mkRectangle (Position 1 1) 9 9
    room rect

data ShellState = ShellState { awaitingCommand :: AwaitingHuman}

app :: App ShellState () ()
app = App   { appDraw = drawGame . fst . awaitingState . awaitingCommand
            , appChooseCursor = chooseCursor
            , appHandleEvent = handleEvent
            , appStartEvent = startEvent
            , appAttrMap = buildAttrMap }

chooseCursor :: ShellState -> [CursorLocation ()] -> Maybe (CursorLocation ())
chooseCursor _ [] = Nothing
chooseCursor _ (l:_) = Just l

handleEvent :: BrickEvent () () -> EventM () ShellState ()
handleEvent (VtyEvent (V.EvKey (V.KChar 'q') [])) = halt
handleEvent (VtyEvent (V.EvKey V.KUp []))       = tryCommand $ Move North
handleEvent (VtyEvent (V.EvKey V.KDown []))     = tryCommand $ Move South
handleEvent (VtyEvent (V.EvKey V.KLeft []))     = tryCommand $ Move West
handleEvent (VtyEvent (V.EvKey V.KRight []))    = tryCommand $ Move East
    
handleEvent _ = pure ()


tryCommand :: Command -> EventM () ShellState ()
tryCommand command = do
    ah <- gets awaitingCommand
    
    case act command ah of
        Just next -> put (ShellState next)
        Nothing -> halt

startEvent :: EventM () ShellState ()
startEvent = pure ()

buildAttrMap :: ShellState -> AttrMap
buildAttrMap _ = attrMap V.defAttr []

    

    