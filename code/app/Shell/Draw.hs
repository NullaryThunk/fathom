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
drawGame fathom = (fmap drawInhabitant (allInhabitants fathom)) ++ [drawLevel $ level fathom]

worldToScreenPos :: Position -> Location
worldToScreenPos (Position x y) = Location { loc = (x, y) }

drawLevel :: Level -> Widget ()
drawLevel lvl = vBox  $  fmap (str . (drawLevelRow lvl) ) ys
    where
        (Rect (Position _ startY) _ height) = bounds lvl 
        ys = [startY .. startY + height - 1]


drawLevelRow :: Level -> Int -> String
drawLevelRow lvl y = fmap (tileChar . (flip tileAt) lvl) positions
    where
        (Rect (Position startX _) width _) = bounds lvl
        positions = fmap (\x -> Position x y) [startX..startX + width - 1]


tileChar :: Maybe Tile -> Char
tileChar Nothing        = ' '
tileChar (Just Floor)   = '.'
tileChar (Just Wall)    = '#' 

drawInhabitant :: Inhabitant -> Widget ()
drawInhabitant i = translateBy (worldToScreenPos $ position i) (str $ inhabitantChar i)



inhabitantChar :: Inhabitant -> String
inhabitantChar i = case controller i of
    Human   -> "@"
    _       -> "g"