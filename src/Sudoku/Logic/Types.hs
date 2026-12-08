module Sudoku.Logic.Types
    ( CandidateState
    , LockedCandidateType(..)
    , LockedCandidate(..)
    , Technique(..)
    , SolverState(..)
    , StepEffect(..)
    , LogicStep(..)
    ) where

import Sudoku.Types
import Sudoku.Regions


-- Estado de candidatos: casillas vacias y sus candidatos.
type CandidateState = [(Position, [Int])]


-- Tecnicas de resolucion, de la mas facil a la mas dificil.
-- El orden (Ord) es el nivel de dificultad.
data Technique
    = NakedSingle
    | HiddenSingle
    | LockedCandidates
    | NakedPair
    deriving (Eq, Ord, Show, Enum, Bounded)


-- Tablero y candidatos, siempre juntos.
data SolverState = SolverState
    { stateBoard      :: Board
    , stateCandidates :: CandidateState
    } deriving (Eq, Show)


-- Lo que cambia un paso: colocar un numero o eliminar candidatos.
data StepEffect
    = Placement Move
    | Elimination [(Position, Int)]
    deriving (Eq, Show)


-- Un paso logico: que tecnica, en que region (si aplica) y que cambia.
data LogicStep = LogicStep
    { stepTechnique :: Technique
    , stepRegion    :: Maybe Region
    , stepEffect    :: StepEffect
    } deriving (Eq, Show)


data LockedCandidateType
    = Pointing
    | Claiming
    deriving (Eq, Show)


data LockedCandidate = LockedCandidate
    { lockedType :: LockedCandidateType
    , lockedNumber :: Int
    , lockedSourceRegion :: Region
    , lockedTargetRegion :: Region
    , lockedSourcePositions :: [Position]
    , lockedEliminationPositions :: [Position]
    } deriving (Eq, Show)

