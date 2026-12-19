module Shell.Draw.Welcome (drawWelcome) where

import Brick
import Brick.Widgets.Center
import qualified Data.List as List

drawWelcome :: Widget ()
drawWelcome = center $ vBox $ fmap hCenter (str (unlines title) :  keyHints)














keyHints :: [Widget n]
keyHints = List.singleton $ hBox [vBox [str "[Enter]", str "[q]"], padLeft (Pad 1) . vBox $ [str "Begin", str "Quit"]] 

title = [" _____ _  _____ _   _  ___  __  __ ","|  ___/ \\|_   _| | | |/ _ \\|  \\/  |","| |_ / _ \\ | | | |_| | | | | |\\/| |","|  _/ ___ \\| | |  _  | |_| | |  | |","|_|/_/   \\_\\_| |_| |_|\\___/|_|  |_|","                                   "]
