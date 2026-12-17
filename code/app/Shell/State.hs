module Shell.State(ShellState (..)) where 
import Fathom.Turn
import Fathom.Events

data ShellState = Playing AwaitingHuman [Event]
                | Welcome

