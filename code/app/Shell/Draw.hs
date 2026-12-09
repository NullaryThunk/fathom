module Shell.Draw (drawGame) where

import Brick
import Fathom.Primitives
import Fathom.State
import Fathom.Mapping.Level
import Fathom.Geography.Rectangle

drawGame :: FathomState -> [Widget ()]
drawGame (FathomState pos lvl) = [drawPlayer pos, drawLevel lvl]

worldToScreenPos :: Position -> Location
worldToScreenPos (Position x y) = Location { loc = (x, y) }

drawPlayer :: Position -> Widget ()
drawPlayer pos = translateBy (worldToScreenPos pos) (str "@")

drawLevel :: Level -> Widget ()
drawLevel lvl = vBox  $  fmap str $ fmap (drawLevelRow lvl) ys 
    where
        (Rect (Position _ startY) _ height) = bounds lvl 
        ys = [startY .. startY + height - 1]


drawLevelRow :: Level -> Int -> String
drawLevelRow lvl y = fmap (tileChar . (flip tileAt) lvl) positions
    where
        (Rect (Position startX _) width _) = bounds lvl
        positions = fmap (\x -> Position x y) [startX..startX + width - 1]


tileChar :: Maybe Tile -> Char
tileChar mTile = case mTile of
    Nothing     -> ' '
    Just tile   -> 
        case tile of
            Floor   -> '.'
            Wall    -> '#'
