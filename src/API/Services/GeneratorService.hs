
module API.Services.GeneratorService
    ( generateSudoku
    , generateRandomSudoku
    ) where

import Sudoku.Evaluation.Types (Difficulty)

import Sudoku.Generator.Intelligent.Types
    ( SearchConfig(..)
    , GenerationResult
    )

import Sudoku.Generator.Intelligent.Intelligent
    ( generateIntelligentSudoku
    )
import Sudoku.Types(Board)
import qualified Sudoku.Generator as Generator


import System.Random (randomRIO)


-- Configuracion del generador inteligente.
defaultSearchConfig :: SearchConfig
defaultSearchConfig =
    SearchConfig
        { beamWidth = 5
        , maxDepth = 8
        , maxEvaluations = 150
        , maxRestarts = 1
        , maxMoves = 12
        }


-- Genera un Sudoku segun la dificultad solicitada.
generateSudoku :: Difficulty -> IO GenerationResult
generateSudoku difficulty =
    generateIntelligentSudoku difficulty defaultSearchConfig


-- Genera un Sudoku con una cantidad aleatoria de casillas vacias.
generateRandomSudoku :: IO (Maybe Board)
generateRandomSudoku = do

    target <- randomRIO (30, 55)

    Generator.generateSudoku target
