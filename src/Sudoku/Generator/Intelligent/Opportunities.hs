
module Sudoku.Generator.Intelligent.Opportunities
    ( analyzeOpportunities
    , analyzeCandidateState
    ) where

import Data.List (intersect, nub, tails)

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
import Sudoku.Generator.Intelligent.Difficulty
    ( DifficultyProfile(..)
    , allowedTechniques
    )

import Data.Maybe (isJust)


-- ============================================================
-- PUBLIC FUNCTIONS
-- ============================================================

-- Analiza un tablero construyendo primero su estado de candidatos.
analyzeOpportunities
    :: GenerationObjective
    -> DifficultyProfile
    -> Board
    -> OpportunityAnalysis
analyzeOpportunities objective profile =
    analyzeCandidateState objective profile
        . initializeCandidateState


-- Analiza un estado de candidatos que ya ha sido construido.
analyzeCandidateState
    :: GenerationObjective
    -> DifficultyProfile
    -> CandidateState
    -> OpportunityAnalysis
analyzeCandidateState objective profile state =
    OpportunityAnalysis
        { actualOpportunities =
            findActualOpportunities state

        , structuralPotentials =
            findStructuralPotentials objective profile state
        }


-- ============================================================
-- ACTUAL OPPORTUNITIES
-- ============================================================

-- Reutiliza los detectores de tecnicas logicas existentes.
findActualOpportunities :: CandidateState -> [LogicStep]
findActualOpportunities state =
    findAllNakedSingles state
        ++ findAllHiddenSingles state
        ++ findAllLockedCandidates state
        ++ findAllNakedPairs state


-- ============================================================
-- STRUCTURAL POTENTIALS
-- ============================================================

-- Selecciona el analisis estructural segun la tarea recibida.
findStructuralPotentials
    :: GenerationObjective
    -> DifficultyProfile
    -> CandidateState
    -> [StructuralPotential]
findStructuralPotentials objective profile state =
    case objective of
        IncreaseDifficulty ->
            findCreationPotentials
                (techniquesToCreate profile)
                state

        DecreaseDifficulty ->
            findDestructionPotentials
                (techniquesToDestroy profile)
                state


-- Tecnicas avanzadas que deben crearse para el nivel objetivo.
techniquesToCreate :: DifficultyProfile -> [Technique]
techniquesToCreate profile =
    filter
        (`elem` profileRequiredAny profile)
        advancedTechniques


-- Tecnicas avanzadas que no pertenecen al nivel objetivo.
techniquesToDestroy :: DifficultyProfile -> [Technique]
techniquesToDestroy profile =
    filter
        (`notElem` allowedTechniques (profileDifficulty profile))
        advancedTechniques


-- Tecnicas estructurales que el generador conoce.
advancedTechniques :: [Technique]
advancedTechniques =
    [ LockedCandidates
    , NakedPair
    ]


-- Busca potenciales de creacion para las tecnicas solicitadas.
findCreationPotentials
    :: [Technique]
    -> CandidateState
    -> [StructuralPotential]
findCreationPotentials techniques state =
    concatMap findForTechnique techniques
    where
        findForTechnique NakedPair =
            findNakedPairCreationPotentials state

        findForTechnique LockedCandidates =
            findLockedCreationPotentials state

        findForTechnique _ = []


-- Busca potenciales de destruccion para las tecnicas solicitadas.
findDestructionPotentials
    :: [Technique]
    -> CandidateState
    -> [StructuralPotential]
findDestructionPotentials techniques state =
    concatMap findForTechnique techniques
    where
        findForTechnique NakedPair =
            findNakedPairDestructionPotentials state

        findForTechnique LockedCandidates =
            findLockedDestructionPotentials state

        findForTechnique _ = []


-- ============================================================
-- NAKED PAIR: CREATION
-- ============================================================

-- Busca dos casillas que puedan convertirse en un Naked Pair
-- mediante la incorporacion de candidatos.
findNakedPairCreationPotentials
    :: CandidateState
    -> [StructuralPotential]
findNakedPairCreationPotentials state =
    concatMap findInRegion allRegions
    where
        findInRegion region =
            let cells =
                    filter
                        (not . null . snd)
                        (candidateCellsInRegion state region)
            in
                [ potential
                | (firstPosition, firstCandidates) : rest <- tails cells
                , (secondPosition, secondCandidates) <- rest
                , potential <- buildNakedPairCreation
                    region
                    cells
                    firstPosition
                    firstCandidates
                    secondPosition
                    secondCandidates
                ]


-- Construye potenciales para una pareja concreta de casillas.
buildNakedPairCreation
    :: Region
    -> [(Position, [Int])]
    -> Position
    -> [Int]
    -> Position
    -> [Int]
    -> [StructuralPotential]
buildNakedPairCreation
    region cells firstPosition firstCandidates
    secondPosition secondCandidates =
        [ StructuralPotential
            { potentialTechnique = NakedPair
            , potentialPatternType = Nothing
            , potentialSourceRegion = region
            , potentialTargetRegion = Nothing
            , potentialPositions =
                [firstPosition, secondPosition]
            , potentialEliminationPositions =
                eliminationPositions
            , potentialCandidates =
                pairCandidates
            , potentialMissingConditions =
                missingConditions
            }
        | pairCandidates <- chooseTwo [1 .. boardSize]

        -- No podemos eliminar candidatos existentes quitando pistas.
        , all (`elem` pairCandidates)
            (firstCandidates ++ secondCandidates)

        -- Cada casilla debe terminar con los dos candidatos.
        , let missingConditions =
                [ CandidateMustBePresent firstPosition number
                | number <- pairCandidates
                , number `notElem` firstCandidates
                ]
                ++
                [ CandidateMustBePresent secondPosition number
                | number <- pairCandidates
                , number `notElem` secondCandidates
                ]

        -- Si no falta ningun candidato, el par ya existe.
        , not (null missingConditions)

        -- Debe haber otras casillas que puedan sufrir eliminaciones.
        , let eliminationPositions =
                nub
                    [ position
                    | (position, candidates) <- cells
                    , position /= firstPosition
                    , position /= secondPosition
                    , any (`elem` candidates) pairCandidates
                    ]

        , not (null eliminationPositions)
        ]


-- ============================================================
-- NAKED PAIR: DESTRUCTION
-- ============================================================

-- Busca Naked Pairs existentes que puedan romperse.
findNakedPairDestructionPotentials
    :: CandidateState
    -> [StructuralPotential]
findNakedPairDestructionPotentials state =
    concatMap findInRegion allRegions
    where
        findInRegion region =
            let cells =
                    candidateCellsInRegion state region
            in
                [ potential
                | (firstPosition, firstCandidates) : rest <- tails cells
                , (secondPosition, secondCandidates) <- rest
                , potential <- buildNakedPairDestruction
                    region
                    cells
                    firstPosition
                    firstCandidates
                    secondPosition
                    secondCandidates
                ]


-- Genera una alternativa de destruccion por cada candidato
-- de cada casilla del Naked Pair.
buildNakedPairDestruction
    :: Region
    -> [(Position, [Int])]
    -> Position
    -> [Int]
    -> Position
    -> [Int]
    -> [StructuralPotential]
buildNakedPairDestruction
    region cells firstPosition firstCandidates
    secondPosition secondCandidates
    | length firstCandidates /= 2 = []

    | firstCandidates /= secondCandidates = []

    | null eliminationPositions = []

    | otherwise =
        [ StructuralPotential
            { potentialTechnique = NakedPair
            , potentialPatternType = Nothing
            , potentialSourceRegion = region
            , potentialTargetRegion = Nothing
            , potentialPositions =
                [firstPosition, secondPosition]
            , potentialEliminationPositions =
                eliminationPositions
            , potentialCandidates =
                firstCandidates
            , potentialMissingConditions =
                [CandidateMustBeAbsent position number]
            }
        | (position, candidates) <-
            [ (firstPosition, firstCandidates)
            , (secondPosition, secondCandidates)
            ]
        , number <- candidates
        ]
    where
        eliminationPositions =
            nub
                [ position
                | (position, candidates) <- cells
                , position /= firstPosition
                , position /= secondPosition
                , any (`elem` candidates) firstCandidates
                ]


-- ============================================================
-- LOCKED CANDIDATES: CREATION
-- ============================================================

-- Busca potenciales Pointing y Claiming.
findLockedCreationPotentials
    :: CandidateState
    -> [StructuralPotential]
findLockedCreationPotentials state =
    findPointingCreationPotentials state
        ++ findClaimingCreationPotentials state


-- ------------------------------------------------------------
-- POINTING CREATION
-- ------------------------------------------------------------

-- Un Pointing se crea cuando los candidatos de un numero
-- dentro de un bloque quedan confinados a una fila o columna.
findPointingCreationPotentials
    :: CandidateState
    -> [StructuralPotential]
findPointingCreationPotentials state =
    concatMap findInBlock [0 .. boardSize - 1]
    where
        findInBlock blockIndex =
            concat
                [ findForNumber blockIndex number
                | number <- [1 .. boardSize]
                ]

        findForNumber blockIndex number =
            let sourceRegion =
                    BlockRegion blockIndex

                sourcePositions =
                    getBlockPositions blockIndex

            in
                concat
                    [ buildLockedCreationPotentials
                        state
                        Pointing
                        sourceRegion
                        sourcePositions
                        (RowRegion row)
                        (getRowPositions row)
                        number
                    | row <- rowsInBlock blockIndex
                    ]
                ++
                concat
                    [ buildLockedCreationPotentials
                        state
                        Pointing
                        sourceRegion
                        sourcePositions
                        (ColumnRegion col)
                        (getColumnPositions col)
                        number
                    | col <- columnsInBlock blockIndex
                    ]


-- ------------------------------------------------------------
-- CLAIMING CREATION
-- ------------------------------------------------------------

-- Un Claiming se crea cuando los candidatos de un numero
-- dentro de una fila o columna quedan confinados a un bloque.
findClaimingCreationPotentials
    :: CandidateState
    -> [StructuralPotential]
findClaimingCreationPotentials state =
    concatMap findInRegion sourceRegions
    where
        sourceRegions =
            [ (RowRegion row, getRowPositions row)
            | row <- [0 .. boardSize - 1]
            ]
            ++
            [ (ColumnRegion col, getColumnPositions col)
            | col <- [0 .. boardSize - 1]
            ]

        findInRegion (sourceRegion, sourcePositions) =
            concat
                [ concat
                    [ buildLockedCreationPotentials
                        state
                        Claiming
                        sourceRegion
                        sourcePositions
                        (BlockRegion blockIndex)
                        (getBlockPositions blockIndex)
                        number
                    | blockIndex <- blocksInRegion sourcePositions
                    ]
                | number <- [1 .. boardSize]
                ]


-- ------------------------------------------------------------
-- COMMON LOCKED CREATION BUILDER
-- ------------------------------------------------------------

-- Construye potenciales de creacion para Pointing o Claiming.
buildLockedCreationPotentials
    :: CandidateState
    -> LockedCandidateType
    -> Region
    -> [Position]
    -> Region
    -> [Position]
    -> Int
    -> [StructuralPotential]
buildLockedCreationPotentials
    state patternType sourceRegion sourcePositions
    targetRegion targetPositions number =
        [ StructuralPotential
            { potentialTechnique = LockedCandidates
            , potentialPatternType = Just patternType
            , potentialSourceRegion = sourceRegion
            , potentialTargetRegion = Just targetRegion
            , potentialPositions = selectedPositions
            , potentialEliminationPositions =
                eliminationPositions
            , potentialCandidates = [number]
            , potentialMissingConditions =
                [ CandidateMustBePresent position number
                | position <- selectedPositions
                , not (hasCandidate state position number)
                ]
            }
        | selectedPositions <- chooseTwo intersectionPositions
                ++ chooseThree intersectionPositions
        
        , all (\position -> isJust (lookup position state)) selectedPositions
        -- El numero debe tener ya algun candidato en la region origen:
        -- si no, esta colocado alli y el patron es inalcanzable.
        , not (null existingPositions)
        -- No podemos quitar candidatos existentes al crear
        -- estructuras mediante la eliminacion de pistas.
        , all (`elem` selectedPositions) existingPositions

        -- Solo interesa un patron que aun necesite crearse.
        , any
      (\position -> not (hasCandidate state position number))
    selectedPositions

        -- El patron debe producir eliminaciones reales.
        , not (null eliminationPositions)
        ]
    where
        intersectionPositions =
            filter (`elem` targetPositions) sourcePositions

        existingPositions =
            filter
                (\position -> hasCandidate state position number)
                sourcePositions

        eliminationPositions =
            [ position
            | position <- targetPositions
            , position `notElem` sourcePositions
            , hasCandidate state position number
            ]


-- ============================================================
-- LOCKED CANDIDATES: DESTRUCTION
-- ============================================================

-- Busca Pointing y Claiming que ya existen y que pueden romperse.
findLockedDestructionPotentials
    :: CandidateState
    -> [StructuralPotential]
findLockedDestructionPotentials state =
    findPointingDestructionPotentials state
        ++ findClaimingDestructionPotentials state


-- ------------------------------------------------------------
-- POINTING DESTRUCTION
-- ------------------------------------------------------------

findPointingDestructionPotentials
    :: CandidateState
    -> [StructuralPotential]
findPointingDestructionPotentials state =
    concatMap findInBlock [0 .. boardSize - 1]
    where
        findInBlock blockIndex =
            concat
                [ findForNumber blockIndex number
                | number <- [1 .. boardSize]
                ]

        findForNumber blockIndex number =
            let sourceRegion =
                    BlockRegion blockIndex

                sourcePositions =
                    getBlockPositions blockIndex

            in
                concat
                    [ buildLockedDestructionPotentials
                        state
                        Pointing
                        sourceRegion
                        sourcePositions
                        (RowRegion row)
                        (getRowPositions row)
                        number
                    | row <- rowsInBlock blockIndex
                    ]
                ++
                concat
                    [ buildLockedDestructionPotentials
                        state
                        Pointing
                        sourceRegion
                        sourcePositions
                        (ColumnRegion col)
                        (getColumnPositions col)
                        number
                    | col <- columnsInBlock blockIndex
                    ]


-- ------------------------------------------------------------
-- CLAIMING DESTRUCTION
-- ------------------------------------------------------------

findClaimingDestructionPotentials
    :: CandidateState
    -> [StructuralPotential]
findClaimingDestructionPotentials state =
    concatMap findInRegion sourceRegions
    where
        sourceRegions =
            [ (RowRegion row, getRowPositions row)
            | row <- [0 .. boardSize - 1]
            ]
            ++
            [ (ColumnRegion col, getColumnPositions col)
            | col <- [0 .. boardSize - 1]
            ]

        findInRegion (sourceRegion, sourcePositions) =
            concat
                [ concat
                    [ buildLockedDestructionPotentials
                        state
                        Claiming
                        sourceRegion
                        sourcePositions
                        (BlockRegion blockIndex)
                        (getBlockPositions blockIndex)
                        number
                    | blockIndex <- blocksInRegion sourcePositions
                    ]
                | number <- [1 .. boardSize]
                ]


-- ------------------------------------------------------------
-- COMMON LOCKED DESTRUCTION BUILDER
-- ------------------------------------------------------------

-- Cada candidato de una estructura existente representa
-- una alternativa independiente para destruirla.
buildLockedDestructionPotentials
    :: CandidateState
    -> LockedCandidateType
    -> Region
    -> [Position]
    -> Region
    -> [Position]
    -> Int
    -> [StructuralPotential]
buildLockedDestructionPotentials
    state patternType sourceRegion sourcePositions
    targetRegion targetPositions number
    | length selectedPositions < 2 = []

    | length selectedPositions > 3 = []

    | not (null outsidePositions) = []

    | null eliminationPositions = []

    | otherwise =
        [ StructuralPotential
            { potentialTechnique = LockedCandidates
            , potentialPatternType = Just patternType
            , potentialSourceRegion = sourceRegion
            , potentialTargetRegion = Just targetRegion
            , potentialPositions = selectedPositions
            , potentialEliminationPositions =
                eliminationPositions
            , potentialCandidates = [number]
            , potentialMissingConditions =
                [ CandidateMustBeAbsent position number ]
            }
        | position <- selectedPositions
        ]
    where
        candidatePositions =
            filter
                (\position -> hasCandidate state position number)
                sourcePositions

        selectedPositions =
            filter (`elem` targetPositions) candidatePositions

        outsidePositions =
            filter (`notElem` targetPositions) candidatePositions

        eliminationPositions =
            [ position
            | position <- targetPositions
            , position `notElem` sourcePositions
            , hasCandidate state position number
            ]


-- ============================================================
-- GENERAL HELPERS
-- ============================================================

-- Obtiene las casillas vacias que tienen estado de candidatos
-- dentro de una region.
candidateCellsInRegion
    :: CandidateState
    -> Region
    -> [(Position, [Int])]
candidateCellsInRegion state region =
    [ (position, candidates)
    | position <- regionPositions region
    , Just candidates <- [lookup position state]
    ]


-- Genera todas las combinaciones de dos elementos.
chooseTwo :: [a] -> [[a]]
chooseTwo [] = []
chooseTwo (first : rest) =
    map (\second -> [first, second]) rest
        ++ chooseTwo rest


-- Genera todas las combinaciones de tres elementos.
chooseThree :: [a] -> [[a]]
chooseThree [] = []

chooseThree (first : rest) =
    [ [first, second, third]
    | (second : remaining) <- tails rest
    , third <- remaining
    ]
    ++ chooseThree rest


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


-- Bloques que intersectan una fila o columna.
blocksInRegion :: [Position] -> [Int]
blocksInRegion positions =
    nub (map getPositionBlockIndex positions)
