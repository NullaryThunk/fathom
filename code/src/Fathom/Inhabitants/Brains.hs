module Fathom.Inhabitants.Brains(think) where
import Fathom.Inhabitants.Core (InhabitantId, Brain (..), Inhabitant (position))
import Fathom.Commands(Command ( Move, Wait ) )    
import Fathom.State
import Fathom.Geography.Position (chebyshev)
import Data.Foldable
import Data.Ord
import Fathom.Geography.Direction (translate)


think :: Brain -> InhabitantId -> FathomState -> Command
think brain iid fathom = case fmap position (inhabitant fathom iid) of
    Nothing -> Wait
    Just myLocation -> case brain of
        Chaser -> case humanInhabitants fathom of
            []      -> Wait
            humans  -> Move $ minimumBy (comparing (\d -> chebyshev (translate d myLocation) closestHuman)) [minBound..maxBound]
                where closestHuman = minimumBy (comparing (chebyshev myLocation)) $ fmap position humans