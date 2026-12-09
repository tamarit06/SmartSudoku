module API.Services.GeneratorService
    ( generateSudoku
    ) where

import Sudoku.Evaluation.Types (Difficulty)
import Sudoku.Generator.Intelligent.Types
    ( SearchConfig(..)
    , GenerationResult
    )
import Sudoku.Generator.Intelligent.Intelligent
    ( generateIntelligentSudoku
    )


defaultSearchConfig :: SearchConfig
defaultSearchConfig =
    SearchConfig
        { beamWidth = 5
        , maxDepth = 8
        , maxEvaluations = 150
        , maxRestarts = 1
        , maxMoves = 12
        }


generateSudoku :: Difficulty -> IO GenerationResult
generateSudoku difficulty =
    generateIntelligentSudoku difficulty defaultSearchConfig
