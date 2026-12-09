module MovesTests (movesSuites) where

import Harness (Suite, Test, check, checkEq)

import Sudoku.Types
import Sudoku.Board (getCell, setCell)
import Sudoku.Regions (Region(..))
import Sudoku.Logic.Types (Technique(..))
import Sudoku.Evaluation.Evaluator (evaluate)

import Sudoku.Generator.Intelligent.Types
import Sudoku.Generator.Intelligent.Moves


-- ============================================================
-- TABLERO DE PRUEBA
-- ============================================================

solutionBoard :: Board
solutionBoard =
    map (map Just)
        [ [5,3,4,6,7,8,9,1,2]
        , [6,7,2,1,9,5,3,4,8]
        , [1,9,8,3,4,2,5,6,7]
        , [8,5,9,7,6,1,4,2,3]
        , [4,2,6,8,5,3,7,9,1]
        , [7,1,3,9,2,4,8,5,6]
        , [9,6,1,5,3,7,2,8,4]
        , [2,8,7,4,1,9,6,3,5]
        , [3,4,5,2,8,6,1,7,9]
        ]


-- Crea un candidato a partir de un tablero válido.
-- La evaluación real se obtiene mediante Evaluator.

makeCandidate :: Board -> [ClueChange] -> Candidate
makeCandidate board history =
    case evaluate board of
        Right evaluation ->
            Candidate
                { candidateBoard = board
                , candidateEvaluation = evaluation
                , candidateDepth = length history
                , candidateScore = 0
                , candidateHistory = history
                }

        Left _ ->
            error "El tablero de prueba no pudo evaluarse."


-- Construye un potencial estructural para las pruebas.

makePotential :: MissingCondition -> StructuralPotential
makePotential condition =
    StructuralPotential
        { potentialTechnique = NakedPair
        , potentialPatternType = Nothing
        , potentialSourceRegion = RowRegion 0
        , potentialTargetRegion = Nothing
        , potentialPositions = [(0, 0), (0, 1)]
        , potentialEliminationPositions = []
        , potentialCandidates = [3, 5]
        , potentialMissingConditions = [condition]
        }


emptyAnalysis :: OpportunityAnalysis
emptyAnalysis =
    OpportunityAnalysis
        { actualOpportunities = []
        , structuralPotentials = []
        }


analysisWith :: MissingCondition -> OpportunityAnalysis
analysisWith condition =
    OpportunityAnalysis
        { actualOpportunities = []
        , structuralPotentials = [makePotential condition]
        }


-- ============================================================
-- HELPERS
-- ============================================================

removeCell :: Board -> Position -> Board
removeCell board (row, col) =
    case setCell board row col Nothing of
        Just newBoard -> newBoard
        Nothing -> error "Posición inválida en el tablero de prueba."


-- ============================================================
-- TESTS: CREACION DE PATRONES
-- ============================================================

creationTests :: [Test]
creationTests =
    [ checkEq
        "Genera eliminacion cuando falta un candidato"
        [ClueRemoved (0, 1) 3]
        (generateMoves
            IncreaseDifficulty
            solutionBoard
            creationCandidate
            creationAnalysis
        )

    , checkEq
        "No genera eliminaciones si no existen potenciales"
        expectedExploratoryRemovals
        (generateMoves
            IncreaseDifficulty
            solutionBoard
            creationCandidate
            emptyAnalysis
        )
    ]
    where
        board = removeCell solutionBoard (0, 0)

        creationCandidate =
            makeCandidate board []

        creationAnalysis =
            analysisWith (CandidateMustBePresent (0, 0) 3)

        expectedExploratoryRemovals =
            [ ClueRemoved (row, col) number
            | row <- [0 .. 8]
            , col <- [0 .. 8]
            , Just (Just number) <- [getCell board row col]
            ]


-- ============================================================
-- TESTS: DESTRUCCION DE PATRONES
-- ============================================================

destructionTests :: [Test]
destructionTests =
    [ checkEq
        "Restaura una pista que permite eliminar un candidato"
        [ClueRestored (0, 1) 3]
        (generateMoves
            DecreaseDifficulty
            solutionBoard
            restorationCandidate
            destructionAnalysis
        )

    , checkEq
        "No restaura una pista que ya fue restaurada"
        []
        (generateMoves
            DecreaseDifficulty
            solutionBoard
            restoredHistoryCandidate
            destructionAnalysis
        )

    , checkEq
        "Reconoce una pista eliminada nuevamente"
        [ClueRestored (0, 1) 3]
        (generateMoves
            DecreaseDifficulty
            solutionBoard
            removedAgainCandidate
            destructionAnalysis
        )
    ]
    where
        board =
            removeCell
                (removeCell solutionBoard (0, 0))
                (0, 1)

        destructionAnalysis =
            analysisWith (CandidateMustBeAbsent (0, 0) 3)

        restorationCandidate =
            makeCandidate board
                [ClueRemoved (0, 1) 3]

        restoredHistoryCandidate =
            makeCandidate solutionBoard
                [ ClueRemoved (0, 1) 3
                , ClueRestored (0, 1) 3
                ]

        removedAgainCandidate =
            makeCandidate board
                [ ClueRemoved (0, 1) 3
                , ClueRestored (0, 1) 3
                , ClueRemoved (0, 1) 3
                ]


-- ============================================================
-- TESTS: MOVIMIENTOS EXPLORATORIOS
-- ============================================================

exploratoryTests :: [Test]
exploratoryTests =
    [ checkEq
        "Propone restaurar pistas eliminadas cuando no hay potenciales"
        [ClueRestored (0, 1) 3]
        (generateMoves
            DecreaseDifficulty
            solutionBoard
            exploratoryCandidate
            emptyAnalysis
        )

    , checkEq
        "No propone restaurar pistas ya restauradas"
        []
        (generateMoves
            DecreaseDifficulty
            solutionBoard
            noRestorationCandidate
            emptyAnalysis
        )
    ]
    where
        board =
            removeCell solutionBoard (0, 1)

        exploratoryCandidate =
            makeCandidate board
                [ClueRemoved (0, 1) 3]

        noRestorationCandidate =
            makeCandidate solutionBoard
                [ ClueRemoved (0, 1) 3
                , ClueRestored (0, 1) 3
                ]


-- ============================================================
-- TESTS: APLICACION DE CAMBIOS
-- ============================================================

applicationTests :: [Test]
applicationTests =
    [ check
        "Elimina una pista cuando el numero coincide"
        (applyClueChange
            solutionBoard
            (ClueRemoved (0, 1) 3)
            == Just (removeCell solutionBoard (0, 1))
        )

    , check
        "No elimina una pista si el numero no coincide"
        (applyClueChange
            solutionBoard
            (ClueRemoved (0, 1) 5)
            == Nothing
        )

    , check
        "Restaura una pista en una casilla vacia"
        (applyClueChange
            (removeCell solutionBoard (0, 1))
            (ClueRestored (0, 1) 3)
            == Just solutionBoard
        )

    , check
        "No restaura una pista en una casilla ocupada"
        (applyClueChange
            solutionBoard
            (ClueRestored (0, 1) 3)
            == Nothing
        )

    , check
        "No acepta posiciones fuera del tablero"
        (applyClueChange
            solutionBoard
            (ClueRemoved (9, 0) 3)
            == Nothing
        )

    , check
        "No restaura números fuera del rango válido"
        (applyClueChange
            (removeCell solutionBoard (0, 1))
            (ClueRestored (0, 1) 10)
            == Nothing
        )
    ]


-- ============================================================
-- SUITES
-- ============================================================

movesSuites :: [Suite]
movesSuites =
    [ ("Intelligent Moves - Creation", creationTests)
    , ("Intelligent Moves - Destruction", destructionTests)
    , ("Intelligent Moves - Exploration", exploratoryTests)
    , ("Intelligent Moves - Application", applicationTests)
    ]
