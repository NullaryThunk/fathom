module Shell.State(ShellState (..)) where 
import Fathom.Turn
import Fathom.Events

data ShellState =
 ShellState { awaitingCommand :: AwaitingHuman, lastEvents :: [Event]}
