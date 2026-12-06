module Sudoku.Logic.Techniques.NakedPair
    ( findNakedPair
    ) where

import Data.List (sort)
import Data.Maybe (listToMaybe, mapMaybe)

import Sudoku.Types
import Sudoku.Regions
import Sudoku.Logic.CandidateState (getCandidatesFromState)
import Sudoku.Logic.Types


-- Busca el primer Naked Pair del tablero y lo devuelve como un paso
-- de eliminaciones.
findNakedPair :: CandidateState -> Maybe LogicStep
findNakedPair state =
    listToMaybe (mapMaybe stepInRegion allRegions)
    where
        stepInRegion region = do
            let positions = regionPositions region

            (firstPosition, secondPosition, pairCandidates) <-
                findNakedPairInRegion state positions

            let eliminations =
                    [ (position, number)
                    | (position, candidates) <- state
                    , position `elem` positions
                    , position /= firstPosition
                    , position /= secondPosition
                    , number <- pairCandidates
                    , number `elem` candidates
                    ]

            Just LogicStep
                { stepTechnique = NakedPair
                , stepRegion = Just region
                , stepEffect = Elimination eliminations
                }


-- Busca un Naked Pair dentro de una region.
findNakedPairInRegion
    :: CandidateState
    -> [Position]
    -> Maybe (Position, Position, [Int])
findNakedPairInRegion state region =
    findPair regionCells
    where
        regionCells =
            [ (position, candidates)
            | position <- region
            , Just candidates <- [getCandidatesFromState position state]
            ]

        findPair [] = Nothing

        findPair ((position, candidates) : rest)
            | length candidates /= 2 =
                findPair rest

            | otherwise =
                case filter ((== sort candidates) . sort . snd) regionCells of
                    [(firstPosition, _), (secondPosition, _)] ->
                        if firstPosition == position
                            && hasEliminations firstPosition secondPosition candidates
                            then Just (firstPosition, secondPosition, candidates)
                            else findPair rest

                    _ ->
                        findPair rest

        hasEliminations firstPosition secondPosition pairCandidates =
            any canEliminate otherCells
            where
                otherCells =
                    [ (cellPosition, cellCandidates)
                    | (cellPosition, cellCandidates) <- regionCells
                    , cellPosition /= firstPosition
                    , cellPosition /= secondPosition
                    ]

                canEliminate (_, cellCandidates) =
                    any (`elem` cellCandidates) pairCandidates