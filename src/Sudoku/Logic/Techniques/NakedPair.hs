
module Sudoku.Logic.Techniques.NakedPair
    ( findNakedPair
    , findAllNakedPairs
    ) where

import Data.List (sort, tails)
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
    |   (firstPosition, firstCandidates) : rest <- tails regionCells
    , (secondPosition, secondCandidates) <- rest
    , length firstCandidates == 2
    , sort firstCandidates == sort secondCandidates

        -- El par debe aparecer exactamente en dos casillas.
    , length
        [ ()
        | (_, candidates) <- regionCells
        , sort candidates == sort firstCandidates
        ] == 2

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
