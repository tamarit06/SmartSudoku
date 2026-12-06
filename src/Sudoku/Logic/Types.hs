module Sudoku.Logic.Types
    ( CandidateState
    , LockedCandidateType(..)
    , LockedCandidate(..)
    ) where

import Sudoku.Types
import Sudoku.Regions


-- Estado de candidatos: casillas vacias y sus candidatos.
type CandidateState = [(Position, [Int])]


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