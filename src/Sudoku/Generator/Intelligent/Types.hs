
module Sudoku.Generator.Intelligent.Types
    ( ClueChange(..)
    , Candidate(..)
    , SearchConfig(..)
    , GenerationResult(..)
    ) where

import Sudoku.Types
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
