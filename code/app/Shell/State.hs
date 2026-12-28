module Shell.State(ShellState (..), InputMode (..)) where 
import Fathom.Turn
import Fathom.Events
import Fathom.Primitives
import Fathom.Commands

data ShellState = Playing AwaitingHuman [Event] InputMode
                | Welcome

data InputMode = Normal | ChoosingDirection (Direction -> Command)

data DirectionChoice = Chose Direction | Cancel