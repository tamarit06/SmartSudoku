
module EvaluationTests
    ( evaluationSuites
    ) where

import Harness
import Fixtures
import Sudoku.Evaluation.Classifier
import Sudoku.Evaluation.Evaluator
import Sudoku.Evaluation.LogicSolver
import Sudoku.Evaluation.Types
import Sudoku.Logic.Types


evaluationSuites :: [Suite]
evaluationSuites =
    [ classifierSuite
    , logicSolverSuite
    , evaluatorSuite
    ]


classifierSuite :: Suite
classifierSuite =
    ( "Classifier"
    ,
        [ checkEq
            "dificultad de cada tecnica"
            [Easy, Easy, Medium, Hard]
            (map techniqueDifficulty [minBound .. maxBound])

        , checkEq
            "tecnica limite de cada nivel"
            [HiddenSingle, LockedCandidates, NakedPair]
            (map difficultyLimit [minBound .. maxBound])

        , checkEq
            "sin pasos no hay tecnica mas dificil"
            Nothing
            (hardestTechnique [])
        ]
    )


logicSolverSuite :: Suite
logicSolverSuite =
    ( "LogicSolver"
    ,
        [ check
            "referencia: se resuelve con singles"
            (isSolvedByLogic HiddenSingle referencePuzzle)

        , check
            "Locked: los singles no bastan"
            (not (isSolvedByLogic HiddenSingle lockedPuzzle))

        , check
            "Locked: se resuelve con Locked Candidates"
            (isSolvedByLogic LockedCandidates lockedPuzzle)

        , check
            "Pair: sin Naked Pair no se resuelve"
            (not (isSolvedByLogic LockedCandidates pairPuzzle))

        , check
            "Pair: se resuelve con Naked Pair"
            (isSolvedByLogic NakedPair pairPuzzle)

        , check
            "Puzzle avanzado: ni con las cuatro tecnicas"
            (not (isSolvedByLogic maxBound expertPuzzle))

        , checkEq
            "sin tecnicas aplicables queda Stuck con todas las vacias"
            (Stuck 57)
            (runOutcome (solveLogically NakedSingle lockedPuzzle))

        , checkEq
            "un tablero completo se da por resuelto sin pasos"
            (SolvedByLogic, 0)
            (let run = solveLogically maxBound referenceSolution
             in (runOutcome run, length (runSteps run)))
        ]
    )


evaluatorSuite :: Suite
evaluatorSuite =
    ( "Evaluator"
    ,
        [ checkEq
            "referencia: Facil"
            (Right (Just Easy))
            (fmap evaluationDifficulty (evaluate referencePuzzle))

        , checkEq
            "referencia: 51 pasos, uno por casilla vacia"
            (Right 51)
            (fmap (length . evaluationSteps) (evaluate referencePuzzle))

        , checkEq
            "referencia: el recuento por tecnica suma los pasos"
            (Right 51)
            (fmap (sum . map snd . evaluationCounts) (evaluate referencePuzzle))

        , checkEq
            "Locked: Medio"
            (Right (Just Medium))
            (fmap evaluationDifficulty (evaluate lockedPuzzle))

        , checkEq
            "Locked: la tecnica mas dificil es Locked Candidates"
            (Right (Just LockedCandidates))
            (fmap evaluationHardest (evaluate lockedPuzzle))

        , checkEq
            "Pair: Dificil"
            (Right (Just Hard))
            (fmap evaluationDifficulty (evaluate pairPuzzle))

        , checkEq
            "Pair: la tecnica mas dificil es Naked Pair"
            (Right (Just NakedPair))
            (fmap evaluationHardest (evaluate pairPuzzle))

        , checkEq
            "Puzzle avanzado: se atasca y queda sin clasificar"
            (Right (Nothing, True))
            (fmap
                (\evaluation ->
                    ( evaluationDifficulty evaluation
                    , isStuck (evaluationOutcome evaluation)
                    )
                )
                (evaluate expertPuzzle)
            )

        , checkEq
            "tablero completo: Facil y sin pasos"
            (Right (Just Easy, 0))
            (fmap
                (\evaluation ->
                    ( evaluationDifficulty evaluation
                    , length (evaluationSteps evaluation)
                    )
                )
                (evaluate referenceSolution)
            )

        , checkEq
            "tablero invalido"
            (Left InvalidBoard)
            (fmap evaluationDifficulty (evaluate duplicateBoard))

        , checkEq
            "tablero sin solucion"
            (Left NoSolution)
            (fmap evaluationDifficulty (evaluate unsolvableBoard))

        , checkEq
            "tablero con varias soluciones"
            (Left MultipleSolutions)
            (fmap evaluationDifficulty (evaluate multiSolutionBoard))
        ]
    )
    where
        isStuck (Stuck _) = True
        isStuck _ = False
