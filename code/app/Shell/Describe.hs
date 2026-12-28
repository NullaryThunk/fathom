module Shell.Describe(describeEvent) where

import Fathom.Events
import Fathom.Geography.Position
import Fathom.Inhabitants.Core

describeEvent :: Event -> Maybe String
describeEvent evt = case evt of
    InhabitantMoved (InhabitantId iid) pos -> Just $ "Inhabitant " ++ show iid ++ " moved to " ++ describePosition pos ++ "."
    InhabitantOpenedDoor (InhabitantId iid) pos -> Just $ "Inhabitant " ++ show iid ++ " opened the door at " ++ describePosition pos ++ "."
    InhabitantClosedDoor (InhabitantId iid) pos -> Just $ "Inhabitant " ++ show iid ++ " closed the door at " ++ describePosition pos ++ "."
    InhabitantSpentTime _ _-> Nothing

describePosition :: Position -> String
describePosition (Position x y) = "(" ++ show x ++ "," ++ show y ++ ")"