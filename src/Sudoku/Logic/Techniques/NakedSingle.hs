module Sudoku.Logic.Techniques.NakedSingle
    ( findNakedSingle
    ) where

import Data.List (find)

import Sudoku.Types
import Sudoku.Logic.Types


-- Busca una celda que tenga exactamente un candidato.
findNakedSingle :: CandidateState -> Maybe LogicStep
findNakedSingle state =
    case find hasOneCandidate state of
        Just ((row, col), [number]) ->
            Just LogicStep
                { stepTechnique = NakedSingle
                , stepRegion = Nothing
                , stepEffect = Placement (Move row col number)
                }

        _ ->
            Nothing
    where
        hasOneCandidate (_, candidates) =
            length candidates == 1