
module Sudoku.Logic.Techniques where

import Data.List (find)

import Sudoku.Types
import Sudoku.Board (applyMove)
import Sudoku.Logic.CandidateState


-- Busca una celda que tenga exactamente un candidato.
findNakedSingle :: CandidateState -> Maybe Move
findNakedSingle state =
    case find hasOneCandidate state of
        Nothing -> Nothing
        Just ((row, col), [number]) ->
            Just (Move row col number)
        Just _ -> Nothing
    where
        hasOneCandidate (_, candidates) =
            length candidates == 1


-- Aplica el Naked Single y actualiza el tablero y los candidatos.
applyNakedSingle :: Board -> CandidateState -> Maybe (Board, CandidateState)
applyNakedSingle board state =
    case findNakedSingle state of
        Nothing -> Nothing
        Just move -> applyMoveAndUpdateState board state move


-- Busca un Hidden Single dentro de una region.
findHiddenSingleInRegion :: CandidateState -> [Position] -> Maybe Move
findHiddenSingleInRegion state positions =
    findSingleNumber [1 .. boardSize]
    where
        findSingleNumber [] = Nothing

        findSingleNumber (number : numbers) =
            case filter (canPlace number) positions of
                [(row, col)] -> Just (Move row col number)
                _ -> findSingleNumber numbers

        canPlace number position =
            case getCandidatesFromState position state of
                Nothing -> False
                Just candidates -> number `elem` candidates


-- Busca un Hidden Single en filas, columnas y bloques.
findHiddenSingle :: CandidateState -> Maybe Move
findHiddenSingle state =
    firstJust (map (findHiddenSingleInRegion state) regions)
    where
        rowRegions =
            [ [(row, col) | col <- [0 .. boardSize - 1]]
            | row <- [0 .. boardSize - 1]
            ]

        columnRegions =
            [ [(row, col) | row <- [0 .. boardSize - 1]]
            | col <- [0 .. boardSize - 1]
            ]

        blockRegions =
            [ [ (row, col)
              | row <- [blockRow * 3 .. blockRow * 3 + 2]
              , col <- [blockCol * 3 .. blockCol * 3 + 2]
              ]
            | blockRow <- [0 .. 2]
            , blockCol <- [0 .. 2]
            ]

        regions = rowRegions ++ columnRegions ++ blockRegions


-- Devuelve el primer resultado encontrado que no sea Nothing.
firstJust :: [Maybe a] -> Maybe a
firstJust [] = Nothing
firstJust (Nothing : results) = firstJust results
firstJust (Just result : _) = Just result


-- Aplica un movimiento y actualiza el estado de candidatos.
applyMoveAndUpdateState :: Board -> CandidateState -> Move -> Maybe (Board, CandidateState)
applyMoveAndUpdateState board state move = do
    newBoard <- applyMove board move
    let newState = updateCandidateStateAfterMove move state
    Just (newBoard, newState)


-- Aplica el Hidden Single y actualiza ambas estructuras.
applyHiddenSingle :: Board -> CandidateState -> Maybe (Board, CandidateState)
applyHiddenSingle board state =
    case findHiddenSingle state of
        Nothing -> Nothing
        Just move -> applyMoveAndUpdateState board state move
