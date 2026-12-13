module Shell.Draw (drawGame, drawShell) where

import Brick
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
import Fathom.State

drawShell :: ShellState -> [Widget ()]
drawShell s = gameWidgets ++ [ translateBy (worldToScreenPos $ Position 0 h) (drawMessageBox evts)]
    where 
        gameWidgets = drawGame fathom
        fathom = fst . awaitingState . awaitingCommand $ s
        evts = lastEvents s
        (Rect _ _ h) =  bounds . level $ fathom

drawMessageBox :: [Event] -> Widget ()
drawMessageBox evts = vBox $ take 3 descriptions
    where descriptions = (fmap str . mapMaybe describeEvent) $ evts 

drawGame :: FathomState -> [Widget ()]
drawGame fathom = [drawLevel fathom]

worldToScreenPos :: Position -> Location
worldToScreenPos (Position x y) = Location { loc = (x, y) }

drawLevel :: FathomState -> Widget ()
drawLevel fathom@(FathomState _ lvl) = vBox  $  fmap (str . (drawLevelRow fathom) ) ys
    where
        (Rect (Position _ startY) _ height) = bounds lvl 
        ys = [startY .. startY + height - 1]


drawLevelRow :: FathomState -> Int -> String
drawLevelRow fathom@(FathomState _ lvl) y = fmap (cellChar fathom) positions
    where
        (Rect (Position startX _) width _) = bounds lvl
        positions = fmap (\x -> Position x y) [startX..startX + width - 1]


cellChar :: FathomState -> Position -> Char
cellChar fathom@(FathomState _ lvl) pos = case inhabitantAt pos fathom of
    Just i -> inhabitantChar i
    Nothing -> tileChar $ tileAt pos lvl

tileChar :: Maybe Tile -> Char
tileChar Nothing        = ' '
tileChar (Just Floor)   = '.'
tileChar (Just Wall)    = '#' 


inhabitantChar :: Inhabitant -> Char
inhabitantChar i = case controller i of
    Human   -> '@'
    _       -> 'g'