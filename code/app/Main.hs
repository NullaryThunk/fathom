{-# LANGUAGE EmptyCase #-}
module Main (main) where

import Fathom.Commands
import Brick
import qualified Graphics.Vty as V
import Shell.Draw
import Fathom.Turn
import Shell.KeyMapping
import Shell.State
import Shell.Theme (themeMap)
import Shell.Action
import Shell.NewGame
import Control.Monad
import Data.Maybe
import qualified Data.Map as Map

main :: IO ()
main = void $ defaultMain app Welcome
 
app :: App ShellState () ()
app = App   { appDraw = drawShell
            , appChooseCursor = chooseCursor
            , appHandleEvent = handleEvent
            , appStartEvent = startEvent
            , appAttrMap = buildAttrMap }

chooseCursor :: ShellState -> [CursorLocation ()] -> Maybe (CursorLocation ())
chooseCursor _ [] = Nothing
chooseCursor _ (l:_) = Just l

handleEvent :: BrickEvent () () -> EventM () ShellState ()
handleEvent (VtyEvent (V.EvKey key [])) = do
    s <- get 
    case s of 
        Welcome -> 
            case Map.lookup key welcomeKeys of
                Just (Do action) -> do put (updateWelcome action)
                Just (Quit) -> halt
                Nothing -> pure()
        Playing ah _ ->
            case Map.lookup key playingKeys of
                Just (Do cmd) -> do put (updatePlaying cmd ah)
                Just (Quit) -> halt
                Nothing -> pure ()
handleEvent _ = pure ()

updatePlaying :: Command -> AwaitingHuman -> ShellState
updatePlaying command ah = case act command ah of
    (events, Just newAh) -> Playing newAh events
    (_, Nothing) -> Welcome

updateWelcome :: WelcomeAction -> ShellState
updateWelcome StartGame = fromMaybe Welcome newGame
            
startEvent :: EventM () ShellState ()
startEvent = pure ()

buildAttrMap :: ShellState -> AttrMap
buildAttrMap _ = themeMap
