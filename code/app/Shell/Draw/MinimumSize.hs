module Shell.Draw.MinimumSize (requireSize) where

import Brick

requireSize :: Int -> Int -> Widget n -> Widget n
requireSize minW minH content = Widget Greedy Greedy $ do
    ctx <- getContext
    if windowWidth ctx < minW || windowHeight ctx < minH
        then render (tooSmall minW minH ctx)
        else render content

tooSmall :: Int -> Int -> Context n -> Widget n
tooSmall minW minH ctx = strWrap $ "Fathom needs a terminal with a minimum size of " ++ minimumDisplay ++ ". Yours is " ++ actualDisplay
    where
        actualDisplay = (show $ windowWidth ctx)  ++ "x" ++ (show $ windowHeight ctx)
        minimumDisplay = show minW ++ "x" ++ show minH
