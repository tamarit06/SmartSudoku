module Sudoku.Logic.Techniques.LockedCandidates
    ( findLockedCandidates
    ) where

import Data.Maybe (listToMaybe)

import Sudoku.Types
import Sudoku.Regions
import Sudoku.Logic.CandidateState (hasCandidate)
import Sudoku.Logic.Types


-- Busca el primer patron de Locked Candidates (Pointing o Claiming)
-- y lo devuelve como un paso de eliminaciones.
findLockedCandidates :: CandidateState -> Maybe LogicStep
findLockedCandidates state =
    fmap toStep (listToMaybe patterns)
    where
        patterns =
            findPointingCandidates state
                ++ findClaimingCandidates state


-- Convierte un patron en un paso. Cada patron ya garantiza que tiene
-- al menos una eliminacion real.
toStep :: LockedCandidate -> LogicStep
toStep locked =
    LogicStep
        { stepTechnique = LockedCandidates
        , stepRegion = Just (lockedSourceRegion locked)
        , stepEffect =
            Elimination
                [ (position, lockedNumber locked)
                | position <- lockedEliminationPositions locked
                ]
        }


-- Posiciones de la region objetivo donde se puede eliminar el numero:
-- las que no son del patron original y todavia lo tienen como candidato.
getLockedCandidateEliminations
    :: CandidateState
    -> Int
    -> [Position]
    -> [Position]
    -> [Position]
getLockedCandidateEliminations state number sourcePositions targetPositions =
    [ position
    | position <- targetPositions
    , position `notElem` sourcePositions
    , hasCandidate state position number
    ]


-- Busca todos los patrones Pointing del tablero.
findPointingCandidates :: CandidateState -> [LockedCandidate]
findPointingCandidates state =
    concatMap findPointingInBlock [0 .. boardSize - 1]
    where
        findPointingInBlock blockIndex =
            concatMap (findPointingForNumber blockIndex) [1 .. boardSize]

        findPointingForNumber blockIndex number =
            case filter
                (\position -> hasCandidate state position number)
                (getBlockPositions blockIndex) of

                positions@((row, col) : _)
                    | length positions < 2 || length positions > 3 ->
                        []

                    | all ((== row) . fst) positions ->
                        createPointing
                            number
                            blockIndex
                            positions
                            (RowRegion row)
                            (getRowPositions row)

                    | all ((== col) . snd) positions ->
                        createPointing
                            number
                            blockIndex
                            positions
                            (ColumnRegion col)
                            (getColumnPositions col)

                _ -> []

        createPointing number blockIndex sourcePositions targetRegion targetPositions
            | null eliminations = []
            | otherwise =
                [ LockedCandidate
                    { lockedType = Pointing
                    , lockedNumber = number
                    , lockedSourceRegion = BlockRegion blockIndex
                    , lockedTargetRegion = targetRegion
                    , lockedSourcePositions = sourcePositions
                    , lockedEliminationPositions = eliminations
                    }
                ]
            where
                eliminations =
                    getLockedCandidateEliminations
                        state
                        number
                        sourcePositions
                        targetPositions


-- Busca todos los patrones Claiming del tablero.
findClaimingCandidates :: CandidateState -> [LockedCandidate]
findClaimingCandidates state =
    concatMap findClaimingInRegion regions
    where
        rowRegions =
            [ (RowRegion row, getRowPositions row)
            | row <- [0 .. boardSize - 1]
            ]

        columnRegions =
            [ (ColumnRegion col, getColumnPositions col)
            | col <- [0 .. boardSize - 1]
            ]

        regions = rowRegions ++ columnRegions

        findClaimingInRegion (sourceRegion, regionCells) =
            concatMap
                (findClaimingForNumber sourceRegion regionCells)
                [1 .. boardSize]

        findClaimingForNumber sourceRegion regionCells number =
            case filter
                (\position -> hasCandidate state position number)
                regionCells of

                positions@(firstPosition : _)
                    | length positions >= 2
                        && length positions <= 3
                        && sameBlock firstPosition positions ->
                            createClaiming
                                sourceRegion
                                number
                                firstPosition
                                positions

                _ -> []

        sameBlock firstPosition =
            all ((== getPositionBlockIndex firstPosition) . getPositionBlockIndex)

        createClaiming sourceRegion number firstPosition positions
            | null eliminations = []
            | otherwise =
                [ LockedCandidate
                    { lockedType = Claiming
                    , lockedNumber = number
                    , lockedSourceRegion = sourceRegion
                    , lockedTargetRegion = BlockRegion blockIndex
                    , lockedSourcePositions = positions
                    , lockedEliminationPositions = eliminations
                    }
                ]
            where
                blockIndex = getPositionBlockIndex firstPosition

                eliminations =
                    getLockedCandidateEliminations
                        state
                        number
                        positions
                        (getBlockPositions blockIndex)