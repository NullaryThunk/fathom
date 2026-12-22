module Shell.Draw.Map (drawGame) where

import Brick hiding (viewport)
import Fathom.Primitives
import Fathom.State
import Fathom.Mapping.Level
import Fathom.Geography.Rectangle
import Fathom.Inhabitants.Core
import Shell.Layout
import Shell.Theme (ThemeRole)
import qualified Shell.Theme as Theme
import Fathom.Mapping.Cell
import Fathom.Rules.Axioms.CellAxioms
import Fathom.Mapping.Features.Doors

drawGame :: FathomState -> Widget ()
drawGame = drawLevel

drawLevel :: FathomState -> Widget ()
drawLevel fathom = case humanInhabitants fathom of
    [] -> str "No player"
    (human:_) -> case maybeViewport of
        Just lvlViewport -> vBox  $  fmap (drawLevelRow fathom lvlViewport) ys
            where
            (Rect (Position _ startY) _ height) = lvlViewport
            ys = [startY .. startY + height - 1]
        Nothing -> str "Invalid viewport"
        where
            maybeViewport = viewport viewportWidth viewportHeight $ position human 

drawLevelRow :: FathomState -> Rectangle -> Int -> Widget ()
drawLevelRow fathom lvlBounds y = hBox $ fmap (drawCell . cellChar fathom) positions
    where
        (Rect (Position startX _) width _) = lvlBounds
        positions = fmap (`Position` y) [startX..startX + width - 1]

drawCell :: (ThemeRole, Char) -> Widget ()
drawCell (role, c) = withAttr (Theme.roleAttr role) (str [c])

viewport :: Int -> Int -> Position -> Maybe Rectangle
viewport w h (Position x y) = mkRectangle o w h
    where
        (screenX, screenY) = (div x w, div y h)
        (xOrigin, yOrigin) = (screenX * w, screenY * h)
        o = Position xOrigin yOrigin

cellChar :: FathomState -> Position -> (ThemeRole, Char)
cellChar fathom@(FathomState _ lvl) pos = case inhabitantAt pos fathom of
    Just i -> inhabitantChar i
    Nothing -> tileChar lvl pos $ cellAt pos lvl

tileChar :: Level -> Position -> Maybe Cell -> (ThemeRole, Char)
tileChar lvl pos mTile =  case mTile of
    Nothing         -> (,) Theme.Empty ' '
    Just cell       -> case feature cell of
        Empty -> (,) Theme.Floor '.'
        Doorway (Door status) -> (,) Theme.Doorway $ if status == Closed then '+' else '\''
        Wall -> (,) Theme.Wall $ case orthogonalNeighbours of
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
        wallToThe dir = maybe False (not . isFloor) $ cellAt (translate dir pos) lvl
inhabitantChar :: Inhabitant -> (ThemeRole, Char)
inhabitantChar i = case controller i of
    Human   -> (,) Theme.Player '@'
    _       -> (,) Theme.Enemy 'g'
