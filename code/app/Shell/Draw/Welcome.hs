module Shell.Draw.Welcome (drawWelcome) where

import Brick
import Brick.Widgets.Center
import qualified Data.List as List
import qualified Shell.Theme as Theme
import Shell.Theme

drawWelcome :: Widget ()
drawWelcome = center $ vBox $ fmap hCenter $ title :  keyHints

keyHints :: [Widget n]
keyHints = List.singleton $ hBox [keys, padLeft (Pad 1) hints]   
    where 
        keys = themed Theme.HintKey . vBox $ [str "[Enter]", str "[q]"]
        hints = themed Theme.HintText .vBox $ [str "Begin", str "Quit"]
title :: Widget ()
title = themed Theme.Title . str . unlines $ [" _____ _  _____ _   _  ___  __  __ ","|  ___/ \\|_   _| | | |/ _ \\|  \\/  |","| |_ / _ \\ | | | |_| | | | | |\\/| |","|  _/ ___ \\| | |  _  | |_| | |  | |","|_|/_/   \\_\\_| |_| |_|\\___/|_|  |_|","                                   "]
