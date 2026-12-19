module Shell.Action(Action (..), WelcomeAction (StartGame)) where

data Action a = Quit | Do a

data WelcomeAction = StartGame 
