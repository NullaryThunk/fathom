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
import Data.Map (Map)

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
        Welcome -> runKey welcomeKeys updateWelcome key
        Playing ah _ -> runKey playingKeys (flip updatePlaying $ ah) key
handleEvent _ = pure ()

runKey :: Map V.Key (Action a) -> (a -> ShellState) -> V.Key -> EventM () ShellState ()
runKey  keyMap f key = case Map.lookup key keyMap of
    Just (Do action) -> do put (f action)
    Just (Quit) -> halt
    Nothing -> pure ()
    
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
