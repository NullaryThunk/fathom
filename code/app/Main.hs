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
import Shell.KeyMapping
import Shell.State
import Shell.Theme (themeMap)
import Shell.Action

main :: IO ()
main = case starter of 
    Nothing -> putStrLn "Could not generate the starter level"
    Just (lvl, startPos) -> 
        let
            initialState = FathomState { inhabitants = initialiseInhabitants startPos, level = lvl}
            (_, mAwaiting) = runUntilHuman initialState 
        in case mAwaiting of
            Nothing -> putStrLn "Could not find a human controlled inhabitant in the game."        
            Just ah -> void $ defaultMain app $ (ShellState ah [])
        
starter :: Maybe (Level, Position)
starter = traverse toInstruction wallTestLayout >>= rooms
    where
        toInstruction (x, y, w, h, carveType) = fmap (\rect -> (rect, carveType)) (mkRectangle (Position x y) w h)

wallTestLayout :: [(Int, Int, Int, Int, CarveType)]
wallTestLayout =
    [ (1, 1, 12, 6, Add)
    , (14, 1, 10, 6, Add)
    , (13, 3, 1, 1, Add)
    , (24, 3, 8, 1, Add)
    , (32, 1, 10, 6, Add)
    , (42, 5, 4, 1, Add)
    , (50, 1, 3, 11, Add)
    , (46, 5, 11, 3, Add)
    , (57, 6, 40, 1, Add)
    , (97, 3, 10, 8, Add)

    , (5, 7, 1, 3, Add)
    , (1, 10, 15, 8, Add)
    , (16, 12, 3, 1, Add)
    , (19, 10, 8, 8, Add)
    , (27, 13, 2, 1, Add)
    , (29, 10, 8, 8, Add)
    , (37, 14, 4, 1, Add)
    , (41, 13, 12, 3, Add)
    , (41, 13, 3, 5, Add)
    , (42, 18, 1, 10, Add)
    , (38, 28, 10, 5, Add)

    , (4, 12, 1, 1, Remove)
    , (12, 12, 1, 1, Remove)
    , (7, 14, 3, 1, Remove)
    , (23, 12, 1, 4, Remove)
    ]

app :: App ShellState () ()
app = App   { appDraw = drawShell
            , appChooseCursor = chooseCursor
            , appHandleEvent = handleEvent
            , appStartEvent = startEvent
            , appAttrMap = buildAttrMap }

chooseCursor :: ShellState -> [CursorLocation ()] -> Maybe (CursorLocation ())
chooseCursor _ [] = Nothing
chooseCursor _ (l:_) = Just l

handleEvent :: BrickEvent () () -> EventM () ShellState ()
handleEvent (VtyEvent (V.EvKey key [])) = case getActionFromKey key of
    Just (Do cmd) -> tryCommand cmd
    Just (Quit) -> halt
    Nothing -> pure ()
handleEvent _ = pure ()

tryCommand :: Command -> EventM () ShellState ()
tryCommand command = do
    ah <- gets awaitingCommand
    
    let (events, maybeNextAh) = act command ah
    modify (\s -> s {lastEvents = events })
    case maybeNextAh of
        Just next -> modify (\s -> s { awaitingCommand = next } )
        Nothing -> halt

startEvent :: EventM () ShellState ()
startEvent = pure ()

buildAttrMap :: ShellState -> AttrMap
buildAttrMap _ = themeMap