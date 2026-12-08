module Sudoku.Evaluation.LogicSolver
    ( solveLogically
    , isSolvedByLogic
    ) where

import Sudoku.Types
import Sudoku.Evaluation.Types
import Sudoku.Logic.CandidateState (hasContradiction)
import Sudoku.Logic.Step (applyStep, initializeSolverState)
import Sudoku.Logic.Techniques (findNextStepUpTo)
import Sudoku.Logic.Types


-- Resuelve un tablero como lo haria una persona: aplica el paso
-- mas facil disponible, y repite desde la tecnica mas barata.
-- Solo usa tecnicas hasta el limite indicado.
solveLogically :: Technique -> Board -> LogicRun
solveLogically limit board =
    go (initializeSolverState board) []
    where
        go :: SolverState -> [LogicStep] -> LogicRun
        go state reversedSteps
            | null candidates =
                finish SolvedByLogic

            | hasContradiction candidates =
                finish Contradiction

            | otherwise =
                case findNextStepUpTo limit state of
                    Nothing ->
                        finish (Stuck (length candidates))

                    Just step ->
                        case applyStep step state of
                            -- Un paso que no cambia nada nunca deberia
                            -- ocurrir; se trata como atasco para no ciclar.
                            Nothing ->
                                finish (Stuck (length candidates))

                            Just next ->
                                go next (step : reversedSteps)
            where
                candidates = stateCandidates state

                finish outcome =
                    LogicRun
                        { runOutcome = outcome
                        , runSteps = reverse reversedSteps
                        , runFinal = state
                        }


-- Comprueba si un tablero se resuelve del todo con tecnicas hasta el limite.
isSolvedByLogic :: Technique -> Board -> Bool
isSolvedByLogic limit board =
    runOutcome (solveLogically limit board) == SolvedByLogic