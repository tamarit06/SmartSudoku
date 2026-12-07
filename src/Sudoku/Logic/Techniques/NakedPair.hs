
module Sudoku.Logic.Techniques.NakedPair
    ( findNakedPair
    , findAllNakedPairs
    ) where

import Data.List (sort)
import Data.Maybe (listToMaybe)

import Sudoku.Types
import Sudoku.Regions
import Sudoku.Logic.CandidateState (getCandidatesFromState)
import Sudoku.Logic.Types


-- Busca todos los Naked Pairs del tablero.
findAllNakedPairs :: CandidateState -> [LogicStep]
findAllNakedPairs state =
    concatMap findPairsInRegion allRegions
    where
        findPairsInRegion region =
            findNakedPairsInRegion state region


-- Busca todos los pares validos de una region.
findNakedPairsInRegion :: CandidateState -> Region -> [LogicStep]
findNakedPairsInRegion state region =
    [ LogicStep
        { stepTechnique = NakedPair
        , stepRegion = Just region
        , stepEffect = Elimination eliminations
        }
    | (firstPosition, firstCandidates) : rest <- [regionCells]
    , (secondPosition, secondCandidates) <- rest
    , length firstCandidates == 2
    , sort firstCandidates == sort secondCandidates
    , let pairCandidates = firstCandidates
    , let eliminations =
            [ (position, number)
            | (position, candidates) <- regionCells
            , position /= firstPosition
            , position /= secondPosition
            , number <- pairCandidates
            , number `elem` candidates
            ]
    , not (null eliminations)
    ]
    where
        regionCells =
            [ (position, candidates)
            | position <- regionPositions region
            , Just candidates <- [getCandidatesFromState position state]
            ]


-- Conserva la interfaz utilizada por el solucionador.
findNakedPair :: CandidateState -> Maybe LogicStep
findNakedPair =
    listToMaybe . findAllNakedPairs
