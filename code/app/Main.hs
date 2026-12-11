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
handleEvent (VtyEvent (V.EvKey (key) [])) = case getCommandFromKey key of
    Nothing -> pure ()
    Just command -> tryCommand command

handleEvent _ = pure ()

keyMap :: Map V.Key Command
keyMap = Map.fromList $ 
    zip [V.KChar 'h', V.KChar 'j', V.KChar 'k', V.KChar 'l', V.KChar 'y', V.KChar 'u',V.KChar 'b', V.KChar 'n'] (fmap Move [West, South, North, East, NorthWest, NorthEast, SouthWest, SouthEast])
    ++ zip [V.KPageDown, V.KPageUp, V.KHome, V.KEnd, V.KUp, V.KUpLeft, V.KUpRight, V.KDown, V.KDownLeft, V.KDownRight , V.KLeft, V.KRight] (fmap Move [SouthEast, NorthEast, NorthWest, SouthWest, North, NorthWest, NorthEast, South, SouthWest, SouthEast, West, East])
    ++ zip [V.KChar '5', V.KChar '.'] [ Wait, Wait]

getCommandFromKey :: V.Key -> Maybe Command
getCommandFromKey key = Map.lookup key keyMap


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

    

    