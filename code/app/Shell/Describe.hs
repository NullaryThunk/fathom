module Shell.Describe(describeEvent) where

import Fathom.Events
import Fathom.Geography.Position

describeEvent :: Event -> Maybe String
describeEvent evt = case evt of
    InhabitantMoved iid pos-> Just $ "Inhabitant " ++ show iid ++ " moved to" ++ describePosition pos ++ "."
    InhabitantSpentTime _ _-> Nothing

describePosition :: Position -> String
describePosition (Position x y) = "(" ++ show x ++ "," ++ show y ++ ")"