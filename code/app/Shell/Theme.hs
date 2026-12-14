module Shell.Theme(ThemeRole(..), roleAttr, roleStyle, themeMap) where
import qualified Graphics.Vty as V
import Brick

data ThemeRole = Wall | Player | Enemy | Floor | Empty deriving (Enum, Bounded)

roleAttr :: ThemeRole -> AttrName
roleAttr Wall       = attrName "wall"
roleAttr Player     = attrName "player"
roleAttr Enemy      = attrName "enemy"
roleAttr Floor      = attrName "floor"
roleAttr Empty      = attrName "empty"

roleStyle :: ThemeRole -> V.Attr
roleStyle Wall      = fg V.brightBlack
roleStyle Player    = V.black `on` V.green
roleStyle Enemy     = fg V.green
roleStyle Floor     = fg V.white
roleStyle Empty     = V.black `on` V.black

themeMap :: AttrMap
themeMap = attrMap V.defAttr $ fmap (\r -> (roleAttr r, roleStyle r)) [minBound..maxBound]