module Shell.Draw (drawGame, drawShell, drawScreen) where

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
import Shell.Theme (ThemeRole)
import qualified Shell.Theme as Theme
import qualified Data.List as List

requireSize :: Int -> Int -> Widget n -> Widget n
requireSize minW minH content = Widget Greedy Greedy $ do
    ctx <- getContext
    if windowWidth ctx < minW || windowHeight ctx < minH 
        then render (tooSmall ctx)
        else render content

tooSmall :: Context n -> Widget n
tooSmall ctx = strWrap $ "Fathom needs a terminal with a minimum size of " ++ minimumDisplay ++ ". Yours is " ++ actualDisplay
    where  
        actualDisplay = (show $ windowWidth ctx)  ++ "x" ++ (show $ windowHeight ctx)
        minimumDisplay = show minimumTerminalWidth ++ "x" ++ show minimumTerminalHeight

drawScreen :: ShellState -> [Widget ()]
drawScreen  = List.singleton . fixedRequiredSize . drawShell
    where fixedRequiredSize = requireSize minimumTerminalWidth minimumTerminalHeight 

drawShell :: ShellState -> Widget ()
drawShell Welcome = drawWelcome
drawShell (Playing ah evts) = drawPlaying ah evts

drawPlaying :: AwaitingHuman -> [Event] -> Widget ()
drawPlaying ah evts = vBox [str "Welcome to fathom", drawGame fathom, (drawMessageBox evts)]
    where fathom = fst . awaitingState $ ah

drawWelcome :: Widget ()
drawWelcome = str "Welcome" 
    
drawMessageBox :: [Event] -> Widget ()
drawMessageBox evts = vBox $ take messageLines descriptions
    where descriptions = (fmap str . mapMaybe describeEvent) $ evts 

drawGame :: FathomState -> Widget ()
drawGame fathom = drawLevel fathom

drawLevel :: FathomState -> Widget ()
drawLevel fathom = case maybeViewport of
    Just lvlViewport -> vBox  $  fmap ((drawLevelRow fathom lvlViewport) ) ys
        where 
        (Rect (Position _ startY) _ height) = lvlViewport 
        ys = [startY .. startY + height - 1]
    Nothing -> str "Invalid viewport"
    where
        maybeViewport = viewport viewportWidth viewportHeight $ position $ head $ humanInhabitants fathom

drawLevelRow :: FathomState -> Rectangle -> Int -> Widget ()
drawLevelRow fathom lvlBounds y = hBox $ fmap drawCell $ fmap (cellChar fathom) positions
    where
        (Rect (Position startX _) width _) = lvlBounds
        positions = fmap (\x -> Position x y) [startX..startX + width - 1]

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
    Nothing -> tileChar lvl pos $ tileAt pos lvl

tileChar :: Level -> Position -> Maybe Tile -> (ThemeRole, Char)
tileChar lvl pos mTile =  case mTile of
    Nothing         -> (,) Theme.Empty ' '
    (Just Floor)    -> (,) Theme.Floor  '.'
    (Just Wall)     -> (,) Theme.Wall $ case orthogonalNeighbours of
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

inhabitantChar :: Inhabitant -> (ThemeRole, Char)
inhabitantChar i = case controller i of
    Human   -> (,) Theme.Player '@'
    _       -> (,) Theme.Enemy 'g'
