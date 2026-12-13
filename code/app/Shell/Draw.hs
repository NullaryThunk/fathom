module Shell.Draw (drawGame, drawShell) where

import Brick hiding (viewport)
import Fathom.Primitives
import Fathom.State
import Fathom.Mapping.Level
import Fathom.Geography.Rectangle
import Fathom.Inhabitants.Core
import Fathom.Events
import Fathom.Turn
import Shell.State
import Shell.Describe (describeEvent)
import Data.Maybe
import Shell.Layout

drawShell :: ShellState -> [Widget ()]
drawShell s = [vBox [str "Welcome to fathom", drawGame fathom, (drawMessageBox $ lastEvents s)]]
    where 
        fathom = fst . awaitingState . awaitingCommand $ s

drawMessageBox :: [Event] -> Widget ()
drawMessageBox evts = vBox $ take messageLines descriptions
    where descriptions = (fmap str . mapMaybe describeEvent) $ evts 

drawGame :: FathomState -> Widget ()
drawGame fathom = drawLevel fathom

drawLevel :: FathomState -> Widget ()
drawLevel fathom = case maybeViewport of
    Just lvlViewport -> vBox  $  fmap (str . (drawLevelRow fathom lvlViewport) ) ys
        where 
        (Rect (Position _ startY) _ height) = lvlViewport 
        ys = [startY .. startY + height - 1]
    Nothing -> str "Invalid viewport"
    where
        maybeViewport = viewport viewportWidth viewportHeight $ position $ head $ humanInhabitants fathom

drawLevelRow :: FathomState -> Rectangle -> Int -> String
drawLevelRow fathom lvlBounds y = fmap (cellChar fathom) positions
    where
        (Rect (Position startX _) width _) = lvlBounds
        positions = fmap (\x -> Position x y) [startX..startX + width - 1]

viewport :: Int -> Int -> Position -> Maybe Rectangle
viewport w h (Position x y) = mkRectangle o w h
    where 
        (screenX, screenY) = (div x w, div y h)
        (xOrigin, yOrigin) = (screenX * w, screenY * h)
        o = Position xOrigin yOrigin

cellChar :: FathomState -> Position -> Char
cellChar fathom@(FathomState _ lvl) pos = case inhabitantAt pos fathom of
    Just i -> inhabitantChar i
    Nothing -> tileChar lvl pos $ tileAt pos lvl



tileChar :: Level -> Position -> Maybe Tile -> Char
tileChar lvl pos mTile = case mTile of
    Nothing         -> ' '
    (Just Floor)    ->  '.'
    (Just Wall)     -> case orthogonalNeighbours of
        (True, False, False, False) -> '│'
        (False, False, True, False) -> '│'
        (True, False, True,  False) -> '│'        
        (False, True, False, False) -> '─'
        (False, False, False, True) -> '─' 
        (False, True, False,  True) -> '─'
        (False, False, True,  True) -> '┐'
        (False, True, True,  False) -> '┌'
        (True, False, False,  True) -> '┘'
        (True, True, False,  False) -> '└'
        (False, True,  True,  True) -> '┬'
        (True, True,  False,  True) -> '┴'
        (True, True,  True,  False) -> '├'
        (True, False,  True,  True) -> '┤'
        (True, True, True, True)    -> '┼'
        (False, False, False, False)-> '┼'

    where
        orthogonalNeighbours = (wallToThe North, wallToThe East, wallToThe South, wallToThe West)
        wallToThe dir = tileAt (translate dir pos) lvl == Just Wall


inhabitantChar :: Inhabitant -> Char
inhabitantChar i = case controller i of
    Human   -> '@'
    _       -> 'g'

