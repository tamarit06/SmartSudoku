module API.Services.LogicSolverService
    ( solveSudokuLogically
    ) where

import Sudoku.Types (Board)
import Sudoku.Logic.Types (Technique(..))
import Sudoku.Evaluation.Types (LogicRun)
import Sudoku.Evaluation.LogicSolver (solveLogically)


-- Resuelve utilizando todas las técnicas lógicas implementadas.
solveSudokuLogically :: Board -> LogicRun
solveSudokuLogically =
    solveLogically NakedPair