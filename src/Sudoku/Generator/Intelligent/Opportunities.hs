
module Sudoku.Generator.Intelligent.Opportunities
    ( analyzeOpportunities
    , analyzeCandidateState
    ) where

import Data.List (intersect, nub,tails)

import Sudoku.Types
import Sudoku.Regions
import Sudoku.Logic.Types
import Sudoku.Logic.CandidateState
    ( initializeCandidateState
    , hasCandidate
    )
import Sudoku.Logic.Techniques.NakedSingle
    ( findAllNakedSingles )
import Sudoku.Logic.Techniques.HiddenSingle
    ( findAllHiddenSingles )
import Sudoku.Logic.Techniques.LockedCandidates
    ( findAllLockedCandidates )
import Sudoku.Logic.Techniques.NakedPair
    ( findAllNakedPairs )
import Sudoku.Generator.Intelligent.Types


-- Analiza las oportunidades y potenciales de un tablero.
analyzeOpportunities :: Board -> OpportunityAnalysis
analyzeOpportunities =
    analyzeCandidateState . initializeCandidateState


-- Analiza un estado de candidatos ya construido.
analyzeCandidateState :: CandidateState -> OpportunityAnalysis
analyzeCandidateState state =
    OpportunityAnalysis
        { actualOpportunities = findActualOpportunities state
        , structuralPotentials = findStructuralPotentials state
        }


-- Reune todas las oportunidades logicas aplicables.
findActualOpportunities :: CandidateState -> [LogicStep]
findActualOpportunities state =
    findAllNakedSingles state
        ++ findAllHiddenSingles state
        ++ findAllLockedCandidates state
        ++ findAllNakedPairs state


-- Busca todos los potenciales estructurales conocidos.
findStructuralPotentials :: CandidateState -> [StructuralPotential]
findStructuralPotentials state =
    findNakedPairPotentials state
        ++ findLockedCandidatePotentials state


-- ============================================================
-- NAKED PAIR
-- ============================================================

-- Busca pares de casillas que podrian convertirse en Naked Pair.
findNakedPairPotentials :: CandidateState -> [StructuralPotential]
findNakedPairPotentials state =
    concatMap findPotentialsInRegion allRegions
    where
        findPotentialsInRegion region =
            let cells = candidateCellsInRegion state region
            in
                [ potential
                | (firstPosition, firstCandidates) : rest <- tails cells
                , (secondPosition, secondCandidates) <- rest
                , potential <- buildNakedPairPotentials
                    region
                    cells
                    firstPosition
                    firstCandidates
                    secondPosition
                    secondCandidates
                ]


-- Construye los potenciales posibles para dos casillas.
buildNakedPairPotentials
    :: Region
    -> [(Position, [Int])]
    -> Position
    -> [Int]
    -> Position
    -> [Int]
    -> [StructuralPotential]
buildNakedPairPotentials region cells firstPosition firstCandidates
        secondPosition secondCandidates =
    mapMaybePotential sharedPairs
    where
        sharedCandidates =
            intersect firstCandidates secondCandidates

        sharedPairs =
            chooseTwo sharedCandidates

        mapMaybePotential pairs =
            [ StructuralPotential
                { potentialTechnique = NakedPair
                , potentialPatternType = Nothing
                , potentialSourceRegion = region
                , potentialTargetRegion = Nothing
                , potentialPositions = [firstPosition, secondPosition]
                , potentialEliminationPositions = eliminationPositions
                , potentialCandidates = pairCandidates
                , potentialMissingConditions = missingConditions
                }
            | pairCandidates <- pairs
            , let missingConditions =
                    [ RemoveCandidateForPotential position number
                    | (position, candidates) <-
                        [ (firstPosition, firstCandidates)
                        , (secondPosition, secondCandidates)
                        ]
                    , number <- candidates
                    , number `notElem` pairCandidates
                    ]
            , not (null missingConditions)
            , let eliminations =
                    [ (position, number)
                    | (position, candidates) <- cells
                    , position /= firstPosition
                    , position /= secondPosition
                    , number <- pairCandidates
                    , number `elem` candidates
                    ]
            , not (null eliminations)
            , let eliminationPositions =
                    nub (map fst eliminations)
            ]


-- Genera todas las combinaciones de dos elementos.
chooseTwo :: [a] -> [[a]]
chooseTwo [] = []
chooseTwo (first : rest) =
    map (\second -> [first, second]) rest
        ++ chooseTwo rest


-- ============================================================
-- LOCKED CANDIDATES
-- ============================================================

-- Busca potenciales Pointing y Claiming.
findLockedCandidatePotentials :: CandidateState -> [StructuralPotential]
findLockedCandidatePotentials state =
    findPointingPotentials state
        ++ findClaimingPotentials state


-- ------------------------------------------------------------
-- POINTING
-- ------------------------------------------------------------

findPointingPotentials :: CandidateState -> [StructuralPotential]
findPointingPotentials state =
    concatMap findPointingInBlock [0 .. boardSize - 1]
    where
        findPointingInBlock blockIndex =
            concat
                [ findPointingForNumber blockIndex number
                | number <- [1 .. boardSize]
                ]

        findPointingForNumber blockIndex number =
            let blockPositions = getBlockPositions blockIndex
                candidatePositions =
                    filter
                        (\position -> hasCandidate state position number)
                        blockPositions
            in
                concat
                    [ buildPointingPotential
                        state
                        number
                        (BlockRegion blockIndex)
                        candidatePositions
                        (RowRegion row)
                        (getRowPositions row)
                    | row <- rowsInBlock blockIndex
                    ]
                ++
                concat
                    [ buildPointingPotential
                        state
                        number
                        (BlockRegion blockIndex)
                        candidatePositions
                        (ColumnRegion col)
                        (getColumnPositions col)
                    | col <- columnsInBlock blockIndex
                    ]


buildPointingPotential
    :: CandidateState
    -> Int
    -> Region
    -> [Position]
    -> Region
    -> [Position]
    -> [StructuralPotential]
buildPointingPotential state number sourceRegion candidatePositions
        targetRegion targetPositions
    | length selectedPositions < 2
        || length selectedPositions > 3 = []

    | null outsidePositions = []
    | null eliminations = []

    | otherwise =
        [ StructuralPotential
            { potentialTechnique = LockedCandidates
            , potentialPatternType = Just Pointing
            , potentialSourceRegion = sourceRegion
            , potentialTargetRegion = Just targetRegion
            , potentialPositions = candidatePositions
            , potentialEliminationPositions = eliminations
            , potentialCandidates = [number]
            , potentialMissingConditions =
                [ RemoveCandidateForPotential position number
                | position <- outsidePositions
                ]
            }
        ]
    where
        selectedPositions =
            filter (`elem` targetPositions) candidatePositions

        outsidePositions =
            filter (`notElem` targetPositions) candidatePositions

        eliminations =
            [ position
            | position <- targetPositions
            , position `notElem` candidatePositions
            , hasCandidate state position number
            ]


-- ------------------------------------------------------------
-- CLAIMING
-- ------------------------------------------------------------

findClaimingPotentials :: CandidateState -> [StructuralPotential]
findClaimingPotentials state =
    concatMap findClaimingInRegion sourceRegions
    where
        sourceRegions =
            [ (RowRegion row, getRowPositions row)
            | row <- [0 .. boardSize - 1]
            ]
            ++
            [ (ColumnRegion col, getColumnPositions col)
            | col <- [0 .. boardSize - 1]
            ]

        findClaimingInRegion (sourceRegion, sourcePositions) =
            concat
                [ findClaimingForNumber
                    sourceRegion sourcePositions number
                | number <- [1 .. boardSize]
                ]

        findClaimingForNumber sourceRegion sourcePositions number =
            let candidatePositions =
                    filter
                        (\position -> hasCandidate state position number)
                        sourcePositions
            in
                concat
                    [ buildClaimingPotential
                        state
                        number
                        sourceRegion
                        candidatePositions
                        (BlockRegion blockIndex)
                        (getBlockPositions blockIndex)
                    | blockIndex <- blocksInRegion candidatePositions
                    ]


buildClaimingPotential
    :: CandidateState
    -> Int
    -> Region
    -> [Position]
    -> Region
    -> [Position]
    -> [StructuralPotential]
buildClaimingPotential state number sourceRegion candidatePositions
        targetRegion targetPositions
    | length selectedPositions < 2
        || length selectedPositions > 3 = []

    | null outsidePositions = []
    | null eliminations = []

    | otherwise =
        [ StructuralPotential
            { potentialTechnique = LockedCandidates
            , potentialPatternType = Just Claiming
            , potentialSourceRegion = sourceRegion
            , potentialTargetRegion = Just targetRegion
            , potentialPositions = candidatePositions
            , potentialEliminationPositions = eliminations
            , potentialCandidates = [number]
            , potentialMissingConditions =
                [ RemoveCandidateForPotential position number
                | position <- outsidePositions
                ]
            }
        ]
    where
        selectedPositions =
            filter (`elem` targetPositions) candidatePositions

        outsidePositions =
            filter (`notElem` targetPositions) candidatePositions

        eliminations =
            [ position
            | position <- targetPositions
            , position `notElem` candidatePositions
            , hasCandidate state position number
            ]


-- ============================================================
-- HELPERS
-- ============================================================

-- Obtiene las casillas con candidatos dentro de una region.
candidateCellsInRegion
    :: CandidateState
    -> Region
    -> [(Position, [Int])]
candidateCellsInRegion state region =
    [ (position, candidates)
    | position <- regionPositions region
    , Just candidates <- [lookup position state]
    ]


-- Filas que atraviesan un bloque.
rowsInBlock :: Int -> [Int]
rowsInBlock blockIndex =
    [startRow .. startRow + 2]
    where
        startRow = (blockIndex `div` 3) * 3


-- Columnas que atraviesan un bloque.
columnsInBlock :: Int -> [Int]
columnsInBlock blockIndex =
    [startCol .. startCol + 2]
    where
        startCol = (blockIndex `mod` 3) * 3


-- Bloques que atraviesan una fila o columna.
blocksInRegion :: [Position] -> [Int]
blocksInRegion positions =
    nub (map getPositionBlockIndex positions)
