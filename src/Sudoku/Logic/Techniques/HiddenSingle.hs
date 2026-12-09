
module Sudoku.Logic.Techniques.HiddenSingle
    ( findHiddenSingle
    , findAllHiddenSingles
    ) where

import Data.List (nubBy)

import Sudoku.Types
import Sudoku.Regions
import Sudoku.Logic.CandidateState (hasCandidate)
import Sudoku.Logic.Types


-- Busca todos los Hidden Singles del tablero.
findAllHiddenSingles :: CandidateState -> [LogicStep]
findAllHiddenSingles state =
    nubBy sameEffect
        [ step
        | region <- allRegions
        , number <- [1 .. boardSize]
        , Just step <- [findSingleInRegion region number]
        ]
    where
        findSingleInRegion region number =
            case filter
                (\position -> hasCandidate state position number)
                (regionPositions region) of

                [(row, col)] ->
                    Just LogicStep
                        { stepTechnique = HiddenSingle
                        , stepRegion = Just region
                        , stepEffect = Placement (Move row col number)
                        }

                _ ->
                    Nothing

        sameEffect first second =
            stepEffect first == stepEffect second


-- Conserva la interfaz utilizada por el solucionador.
findHiddenSingle :: CandidateState -> Maybe LogicStep
findHiddenSingle state =
    case findAllHiddenSingles state of
        (step : _) -> Just step
        [] -> Nothing
