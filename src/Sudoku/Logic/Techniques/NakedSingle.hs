
module Sudoku.Logic.Techniques.NakedSingle
    ( findNakedSingle
    , findAllNakedSingles
    ) where

import Sudoku.Types
import Sudoku.Logic.Types


-- Busca todos los Naked Singles.
findAllNakedSingles :: CandidateState -> [LogicStep]
findAllNakedSingles state =
    [ LogicStep
        { stepTechnique = NakedSingle
        , stepRegion = Nothing
        , stepEffect = Placement (Move row col number)
        }
    | ((row, col), [number]) <- state
    ]


-- Conserva la interfaz utilizada por el solucionador.
findNakedSingle :: CandidateState -> Maybe LogicStep
findNakedSingle =
    safeHead . findAllNakedSingles
    where
        safeHead [] = Nothing
        safeHead (step : _) = Just step
