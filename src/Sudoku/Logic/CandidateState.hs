module Sudoku.Logic.CandidateState where

import Sudoku.Types
import Sudoku.Logic.Types
import Sudoku.Candidates (findEmptyCells, getCellCandidates)
import Sudoku.Regions
import Data.List (sort)



-- Construye el estado inicial de candidatos a partir del tablero.
initializeCandidateState :: Board -> CandidateState
initializeCandidateState board =
    getCellCandidates board (findEmptyCells board)


-- Obtiene los candidatos de una posicion.
getCandidatesFromState :: Position -> CandidateState -> Maybe [Int]
getCandidatesFromState position state =
    lookup position state


-- Elimina un candidato concreto de una posicion.
removeCandidate :: Position -> Int -> CandidateState -> CandidateState
removeCandidate position number =
    map removeFromCell
    where
        removeFromCell (cellPosition, candidates)
            | cellPosition == position =
                (cellPosition, filter (/= number) candidates)

            | otherwise = (cellPosition, candidates)


-- Elimina una posicion del estado porque ya fue ocupada.
removePosition :: Position -> CandidateState -> CandidateState
removePosition position =
    filter (\(cellPosition, _) -> cellPosition /= position)


-- Actualiza los candidatos despues de colocar un numero.
updateCandidateStateAfterMove :: Move -> CandidateState -> CandidateState
updateCandidateStateAfterMove move state =
    map removeNumberFromPeers remainingCells
    where
        position = (moveRow move, moveColumn move)
        number = moveNumber move

        -- Quitamos la celda que acabamos de ocupar.
        remainingCells = removePosition position state

        -- Comprueba si dos posiciones comparten una region.
        arePeers (row, col) (otherRow, otherCol) =
            row == otherRow
                || col == otherCol
                || (row `div` 3 == otherRow `div` 3
                    && col `div` 3 == otherCol `div` 3)

        -- Elimina el numero colocado de las celdas relacionadas.
        removeNumberFromPeers (cellPosition, candidates)
            | arePeers position cellPosition =
                (cellPosition, filter (/= number) candidates)

            | otherwise = (cellPosition, candidates)

            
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


-- Busca el primer Naked Pair del tablero.
-- Devuelve las posiciones, los candidatos y la region.
findNakedPair
    :: CandidateState
    -> Maybe (Position, Position, [Int], [Position])
findNakedPair state =
    findPairInRegions regions
    where
        regions =allRegionPositions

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

        findPairInRegions [] = Nothing

        findPairInRegions (region : remainingRegions) =
            case findNakedPairInRegion state region of
                Just (position1, position2, candidates) ->
                    Just (position1, position2, candidates, region)

                Nothing ->
                    findPairInRegions remainingRegions


-- Aplica las eliminaciones del primer Naked Pair encontrado.
applyNakedPair :: CandidateState -> Maybe CandidateState
applyNakedPair state =
    case findNakedPair state of
        Nothing -> Nothing

        Just (position1, position2, pairCandidates, region) ->
            Just (map eliminateCandidates state)
            where
                eliminateCandidates (position, candidates)
                    | position `elem` region
                        && position /= position1
                        && position /= position2 =
                            ( position
                            , filter (`notElem` pairCandidates) candidates
                            )

                    | otherwise =
                        (position, candidates)

