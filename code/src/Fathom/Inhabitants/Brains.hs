module Fathom.Inhabitants.Brains where
import Fathom.Inhabitants.Core (InhabitantId, Brain)
import Fathom.Commands
import Fathom.State
import Fathom.Geography.Direction (Direction(East))

think :: Brain -> InhabitantId -> FathomState -> Command
think brain iid fathom = Move East