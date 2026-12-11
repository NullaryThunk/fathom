module Main (main) where

import Fathom.State
import Fathom.Primitives
import Fathom.Commands
import Fathom.Mapping.Generation
import Fathom.Geography.Rectangle
import Brick
import Control.Monad
import qualified Graphics.Vty as V
import Fathom.Mapping.Level
import Shell.Draw
import Fathom.Turn
import qualified Data.Map as Map
import Data.Map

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
handleEvent (VtyEvent (V.EvKey V.KUp []))       = tryMove North
handleEvent (VtyEvent (V.EvKey V.KDown []))     = tryMove South
handleEvent (VtyEvent (V.EvKey V.KLeft []))     = tryMove West
handleEvent (VtyEvent (V.EvKey V.KRight []))    = tryMove East
handleEvent (VtyEvent (V.EvKey (key) [])) = case getCommandFromKey key of
    Nothing -> halt
    Just command -> tryCommand command

handleEvent _ = pure ()

keyMap :: Map Char Command
keyMap = Map.fromList $ zip ['h', 'j', 'k', 'l', 'y','u','b','n'] (fmap Move [West, South, North, East, NorthWest, NorthEast, SouthWest, SouthEast])

getCommandFromKey :: V.Key -> Maybe Command
getCommandFromKey (V.KChar c) = Map.lookup c keyMap
getCommandFromKey _ = Nothing

tryMove :: Fathom.Primitives.Direction -> EventM () ShellState ()
tryMove d = tryCommand $ Move d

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

    

    