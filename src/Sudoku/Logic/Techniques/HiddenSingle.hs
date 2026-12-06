module Sudoku.Logic.Techniques.HiddenSingle
    ( findHiddenSingle
    ) where

import Data.Maybe (listToMaybe, mapMaybe)

import Sudoku.Types
import Sudoku.Regions
import Sudoku.Logic.CandidateState (hasCandidate)
import Sudoku.Logic.Types


-- Busca un Hidden Single en filas, columnas y bloques (en ese orden).
findHiddenSingle :: CandidateState -> Maybe LogicStep
findHiddenSingle state =
    listToMaybe (mapMaybe (findHiddenSingleInRegion state) allRegions)


-- Busca un Hidden Single dentro de una region: un numero que solo
-- cabe en una casilla de esa region.
findHiddenSingleInRegion :: CandidateState -> Region -> Maybe LogicStep
findHiddenSingleInRegion state region =
    listToMaybe (mapMaybe singleFor [1 .. boardSize])
    where
        positions = regionPositions region

        singleFor number =
            case filter (\position -> hasCandidate state position number) positions of
                [(row, col)] ->
                    Just LogicStep
                        { stepTechnique = HiddenSingle
                        , stepRegion = Just region
                        , stepEffect = Placement (Move row col number)
                        }

                _ ->
                    Nothing