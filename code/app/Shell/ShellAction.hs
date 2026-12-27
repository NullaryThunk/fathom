module Shell.ShellAction(ShellAction (..), WelcomeAction (StartGame)) where

data ShellAction a = Quit | Do a

data WelcomeAction = StartGame 
