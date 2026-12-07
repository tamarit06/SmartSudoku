module Sudoku.Evaluation.Types
    ( Difficulty(..)
    , LogicOutcome(..)
    , LogicRun(..)
    , Evaluation(..)
    , EvaluationError(..)
    ) where

import Sudoku.Logic.Types


-- Niveles de dificultad, de menor a mayor.
data Difficulty
    = Easy
    | Medium
    | Hard
    | Expert
    deriving (Eq, Ord, Show, Enum, Bounded)


-- Como termina el resolvedor logico.
data LogicOutcome
    = SolvedByLogic
    | Stuck Int          -- casillas que quedan vacias
    | Contradiction
    deriving (Eq, Show)


-- Resultado bruto de resolver con tecnicas logicas.
data LogicRun = LogicRun
    { runOutcome :: LogicOutcome
    , runSteps   :: [LogicStep]
    , runFinal   :: SolverState
    } deriving (Eq, Show)


-- Evaluacion completa de un tablero.
data Evaluation = Evaluation
    { evaluationDifficulty :: Difficulty
    , evaluationScore      :: Int
    , evaluationOutcome    :: LogicOutcome
    , evaluationSteps      :: [LogicStep]
    , evaluationHardest    :: Maybe Technique
    , evaluationCounts     :: [(Technique, Int)]
    } deriving (Eq, Show)
-- Por que un tablero no se puede evaluar.
data EvaluationError
    = InvalidBoard
    | NoSolution
    | MultipleSolutions
    deriving (Eq, Show)