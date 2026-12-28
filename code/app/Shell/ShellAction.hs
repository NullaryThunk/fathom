module Shell.ShellAction(ShellAction (..), WelcomeAction (StartGame), KeyAction (..)) where
import Fathom.Commands
import Fathom.Primitives

data ShellAction a = Quit | Do a

data WelcomeAction = StartGame 

data KeyAction = ExecuteCommand Command | AskForDirection (Direction -> Command)