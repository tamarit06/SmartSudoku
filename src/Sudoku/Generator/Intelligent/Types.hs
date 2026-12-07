module Sudoku.Generator.Intelligent.Types
    ( ClueChange(..)
    , Candidate(..)
    , SearchConfig(..)
    , GenerationResult(..)
    , MissingCondition(..)
    , StructuralPotential(..)
    , OpportunityAnalysis(..)
    , CandidateRanking(..)
    ,GenerationObjective(..)
    ) where

import Sudoku.Types
import Sudoku.Regions (Region)
import Sudoku.Logic.Types
    ( Technique
    , LockedCandidateType
    , LogicStep
    )
import Sudoku.Evaluation.Types


-- Registra una modificacion realizada sobre las pistas.
data ClueChange
    = ClueRemoved Position Int
    | ClueRestored Position Int
    deriving (Eq, Show)


-- Representa un tablero que el generador esta explorando.
data Candidate = Candidate
    { candidateBoard      :: Board
    , candidateEvaluation :: Evaluation
    , candidateDepth      :: Int
    , candidateScore      :: Int
    , candidateHistory    :: [ClueChange]
    } deriving (Eq, Show)


-- Limites que controlan la busqueda inteligente.
data SearchConfig = SearchConfig
    { beamWidth       :: Int
    , maxDepth        :: Int
    , maxEvaluations  :: Int
    , maxRestarts     :: Int
    } deriving (Eq, Show)


-- Posibles resultados de la generacion.
data GenerationResult
    = ExactDifficulty Board Evaluation
    | BestAvailable Board Evaluation
    | NoCandidateFound
    deriving (Eq, Show)


-- Condicion que debe cumplirse para completar un patron.
data MissingCondition
    = CandidateMustBePresent Position Int
    | CandidateMustBeAbsent Position Int
    deriving (Eq, Show)

-- Patron incompleto que podria convertirse en una tecnica aplicable.
data StructuralPotential = StructuralPotential
    { potentialTechnique           :: Technique
    , potentialPatternType         :: Maybe LockedCandidateType
    , potentialSourceRegion        :: Region
    , potentialTargetRegion        :: Maybe Region
    , potentialPositions           :: [Position]
    , potentialEliminationPositions :: [Position]
    , potentialCandidates          :: [Int]
    , potentialMissingConditions   :: [MissingCondition]
    } deriving (Eq, Show)


-- Analisis completo de las posibilidades logicas de un tablero.
data OpportunityAnalysis = OpportunityAnalysis
    { actualOpportunities :: [LogicStep]
    , structuralPotentials :: [StructuralPotential]
    } deriving (Eq, Show)


-- ============================================================
-- RANKING
-- ============================================================

-- Los candidatos exactos tienen prioridad sobre los exploratorios.
-- El orden de los campos determina el orden lexicografico.
data CandidateRanking
    = ExploratoryRanking
        { rankingProximity       :: Int
        , rankingStructural      :: Int
        , rankingLogicalProgress :: Int
        , rankingEvaluatorScore  :: Int
        , rankingEmptyCells      :: Int
        }
    | ExactRanking
        { rankingEmptyCells     :: Int
        , rankingEvaluatorScore :: Int
        }
    deriving (Eq, Ord, Show)

data GenerationObjective
    = IncreaseDifficulty
    | DecreaseDifficulty
    deriving (Eq, Show)