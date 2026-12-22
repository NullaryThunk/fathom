module Shell.Theme(ThemeRole(..), roleAttr, roleStyle, themeMap, themed) where
import qualified Graphics.Vty as V
import Brick

data ThemeRole  = Wall | Player | Enemy | Floor | Empty
                | Title | HintKey | HintText | Doorway deriving (Enum, Bounded)

roleAttr :: ThemeRole -> AttrName
roleAttr Wall         = attrName "wall"
roleAttr Player       = attrName "player"
roleAttr Enemy        = attrName "enemy"
roleAttr Floor        = attrName "floor"
roleAttr Title        = attrName "title"
roleAttr HintKey      = attrName "hintKey"
roleAttr HintText     = attrName "hintText"
roleAttr Doorway      = attrName "doorway"
roleAttr Empty        = attrName "empty"



roleStyle :: ThemeRole -> V.Attr
roleStyle Wall      = fg V.brightBlack
roleStyle Player    = V.black `on` V.green
roleStyle Enemy     = fg V.green
roleStyle Floor     = fg V.white
roleStyle Title     = V.withStyle (fg V.brightCyan) V.bold
roleStyle HintKey   = fg V.yellow
roleStyle HintText  = fg V.white
roleStyle Empty     = V.black `on` V.black
roleStyle Doorway   = fg V.yellow

themeMap :: AttrMap
themeMap = attrMap V.defAttr $ fmap (\r -> (roleAttr r, roleStyle r)) [minBound..maxBound]

themed :: ThemeRole -> Widget n -> Widget n
themed w = withAttr (roleAttr w)
