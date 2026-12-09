module Shell.Draw (drawGame) where

import Brick
import Fathom.Primitives
import Fathom.State
import Fathom.Mapping.Level
import Fathom.Geography.Rectangle
import Fathom.Inhabitants.Core

drawGame :: FathomState -> [Widget ()]
drawGame fathom = (drawInhabitants (allInhabitants fathom)) ++ [drawLevel $ level fathom]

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

drawInhabitants :: [Inhabitant] -> [Widget ()]
drawInhabitants inhabitants = fmap drawInhabitant inhabitants

drawInhabitant :: Inhabitant -> Widget ()
drawInhabitant i = translateBy (worldToScreenPos $ position i) (str $ inhabitantChar i)

drawPlayer :: Position -> Widget ()
drawPlayer pos = translateBy (worldToScreenPos pos) (str "@")

inhabitantChar :: Inhabitant -> String
inhabitantChar i = case controller i of
    Human   -> "@"
    _       -> "g"