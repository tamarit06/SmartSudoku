module Sudoku.Types where

-- Una casilla puede contener un numero o estar vacia.
type Cell = Maybe Int

-- Un tablero es una lista de filas.
-- Cada fila es una lista de casillas.
type Board = [[Cell]]

-- Dimensiones del tablero.
boardSize :: Int
boardSize = 9

-- Representa un movimiento de Sudoku.
data Move = Move
    { moveRow    :: Int
    , moveColumn :: Int
    , moveNumber :: Int
    }
    deriving (Show, Eq)

type Position = (Int, Int)

data SolveStep
    = CellSelected Position [Int]
    | NumberTried Position Int
    | DeadEnd Position Int
    | Backtrack Position Int
    deriving (Show, Eq)

type CandidateState = [(Position, [Int])]


data LockedCandidateType
    = Pointing
    | Claiming
    deriving (Eq, Show)


data LockedRegion
    = RowRegion Int
    | ColumnRegion Int
    | BlockRegion Int
    deriving (Eq, Show)


data LockedCandidate = LockedCandidate
    { lockedType :: LockedCandidateType
    , lockedNumber :: Int
    , lockedSourceRegion :: LockedRegion
    , lockedTargetRegion :: LockedRegion
    , lockedSourcePositions :: [Position]
    , lockedEliminationPositions :: [Position]
    } deriving (Eq, Show)
