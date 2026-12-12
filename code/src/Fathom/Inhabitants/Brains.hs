module Fathom.Inhabitants.Brains(think) where
import Fathom.Inhabitants.Core (InhabitantId, Brain (..), Inhabitant (position))
import Fathom.Commands
import Fathom.State
import Fathom.Geography.Position (chebyshev)
import Data.Foldable
import Data.Ord
import Fathom.Geography.Direction (neighbours, translate)


think :: Brain -> InhabitantId -> FathomState -> Command
think brain iid fathom = case fmap position (inhabitant fathom iid) of
    Nothing -> Wait
    Just myLocation ->
        case brain of
        Chaser -> case humanInhabitants fathom of
            []      -> Wait
            humans  -> Move $ fst $ minimumBy (comparing snd) possibleStepsAndDistances
                where
                humanPositions = fmap position humans
                closestHuman = minimumBy (comparing (chebyshev myLocation)) humanPositions
                possibleStepsAndDistances = fmap (\d -> (d ,chebyshev (translate d myLocation) closestHuman) ) [minBound..maxBound]