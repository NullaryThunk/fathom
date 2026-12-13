module Shell.Layout
    ( gameAreaWidth
    , gameAreaHeight
    , messageLines
    , statusLines
    , viewportWidth
    , viewportHeight
    , minimumTerminalWidth
    , minimumTerminalHeight
    ) where

gameAreaWidth :: Int
gameAreaWidth = 80

gameAreaHeight :: Int
gameAreaHeight = 24

messageLines :: Int
messageLines = 3

statusLines :: Int
statusLines = 1

viewportWidth :: Int
viewportWidth = gameAreaWidth

viewportHeight :: Int
viewportHeight = gameAreaHeight - messageLines - statusLines

minimumTerminalWidth :: Int
minimumTerminalWidth = gameAreaWidth

minimumTerminalHeight :: Int
minimumTerminalHeight = gameAreaHeight
