module Shell.State(ShellState (..), InputMode (..)) where 
import Fathom.Turn
import Fathom.Events

data ShellState = Playing AwaitingHuman [Event] InputMode
                | Welcome

data InputMode = Normal | ChoosingDirection                 