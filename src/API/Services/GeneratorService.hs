
module API.Services.GeneratorService
    ( generateSudoku
    , generateRandomSudoku
    ) where

import Sudoku.Evaluation.Types
    ( Difficulty
    , EvaluationError
    , evaluationDifficulty
    )

import Sudoku.Evaluation.Evaluator
    ( evaluate
    )

import Sudoku.Generator.Intelligent.Types
    ( SearchConfig(..)
    , GenerationResult
    )

import Sudoku.Generator.Intelligent.Intelligent
    ( generateIntelligentSudoku
    )

import Sudoku.Types (Board)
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


-- Genera un Sudoku aleatorio, conserva su solucion
-- unica y evalua su dificultad.

generateRandomSudoku
    :: IO (Maybe (Either EvaluationError (Board, Board, Maybe Difficulty)))

generateRandomSudoku = do

    target <- randomRIO (30, 55)

    result <- Generator.generateSudokuWithSolution target

    case result of

        Nothing ->
            pure Nothing

        Just (solution, puzzle) ->

            pure $
                Just $
                    fmap
                        (\evaluation ->
                            ( puzzle
                            , solution
                            , evaluationDifficulty evaluation
                            )
                        )
                        (evaluate puzzle)
