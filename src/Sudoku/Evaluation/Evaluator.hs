module Sudoku.Evaluation.Evaluator
    ( evaluate
    ) where

import Sudoku.Types
import Sudoku.Board (isValidBoard)
import Sudoku.Solver (countSolutions)
import Sudoku.Evaluation.Classifier
import Sudoku.Evaluation.LogicSolver
import Sudoku.Evaluation.Types
import Sudoku.Logic.Types
import Sudoku.Evaluation.Scoring


-- Evalua la dificultad de un tablero.
-- Solo se evaluan tableros validos con solucion unica.
evaluate :: Board -> Either EvaluationError Evaluation
evaluate board
    | not (isValidBoard board) =
        Left InvalidBoard

    | otherwise =
        case countSolutions board of
            0 -> Left NoSolution
            1 -> Right (buildEvaluation (solveLogically maxBound board))
            _ -> Left MultipleSolutions


buildEvaluation run =
    Evaluation
        { evaluationDifficulty = classify run
        , evaluationScore = calculateScore steps
        , evaluationOutcome = runOutcome run
        , evaluationSteps = steps
        , evaluationHardest = hardestTechnique steps
        , evaluationCounts =
            [ (technique, used)
            | technique <- [minBound .. maxBound]
            , let used = length (filter ((== technique) . stepTechnique) steps)
            , used > 0
            ]
        }
    where
        steps = runSteps run