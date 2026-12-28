{-# LANGUAGE TupleSections #-}
module Shell.NewGame(newGame) where
import Fathom.Mapping.Level
import Fathom.Geography.Position
import Fathom.Mapping.Generation
import Fathom.Geography.Rectangle
import Shell.State
import Fathom.Turn
import Fathom.State
import Fathom.Mapping.Cell

newGame :: Maybe ShellState
newGame = do
    (lvl, startPos) <- starter
    let lvlWithDoors = addDoors lvl
    let initialState = FathomState { inhabitants = initialiseInhabitants startPos, level = lvlWithDoors}
    let (events, mAwaiting) = runUntilHuman initialState
    ah <- mAwaiting
    pure $ Playing ah events Normal

starter :: Maybe (Level, Position)
starter = traverse toInstruction wallTestLayout >>= rooms
    where
        toInstruction (x, y, w, h, carveType) = fmap (, carveType) (mkRectangle (Position x y) w h)

wallTestLayout :: [(Int, Int, Int, Int, CarveType)]
wallTestLayout =
    [ (1, 1, 12, 6, Add)
    , (14, 1, 10, 6, Add)
    , (13, 3, 1, 1, Add)
    , (24, 3, 8, 1, Add)
    , (32, 1, 10, 6, Add)
    , (42, 5, 4, 1, Add)
    , (50, 1, 3, 11, Add)
    , (46, 5, 11, 3, Add)
    , (57, 6, 40, 1, Add)
    , (97, 3, 10, 8, Add)

    , (5, 7, 1, 3, Add)
    , (1, 10, 15, 8, Add)
    , (16, 12, 3, 1, Add)
    , (19, 10, 8, 8, Add)
    , (27, 13, 2, 1, Add)
    , (29, 10, 8, 8, Add)
    , (37, 14, 4, 1, Add)
    , (41, 13, 12, 3, Add)
    , (41, 13, 3, 5, Add)
    , (42, 18, 1, 10, Add)
    , (38, 28, 10, 5, Add)

    , (4, 12, 1, 1, Remove)
    , (12, 12, 1, 1, Remove)
    , (7, 14, 3, 1, Remove)
    , (23, 12, 1, 4, Remove)
    ]

doorLocations :: [(Position, Feature)]
doorLocations = [(Position 13 3, closedDoor),(Position 5 7, openDoor)]

addDoors :: Level -> Level
addDoors lvl = foldr (\(p, feat) acc -> updateCell (updateFeature feat) p acc) lvl doorLocations
