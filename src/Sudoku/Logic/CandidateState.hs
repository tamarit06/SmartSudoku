module Sudoku.Logic.CandidateState
    ( initializeCandidateState
    , getCandidatesFromState
    , hasCandidate
    , removeCandidate
    , removePosition
    , updateCandidateStateAfterMove
    , hasContradiction
    ) where

import Sudoku.Types
import Sudoku.Regions (arePeers)
import Sudoku.Candidates (findEmptyCells, getCellCandidates)
import Sudoku.Logic.Types


-- Construye el estado inicial de candidatos a partir del tablero.
initializeCandidateState :: Board -> CandidateState
initializeCandidateState board =
    getCellCandidates board (findEmptyCells board)


-- Obtiene los candidatos de una posicion.
getCandidatesFromState :: Position -> CandidateState -> Maybe [Int]
getCandidatesFromState position state =
    lookup position state


-- Comprueba si una posicion contiene un candidato.
hasCandidate :: CandidateState -> Position -> Int -> Bool
hasCandidate state position number =
    case getCandidatesFromState position state of
        Nothing -> False
        Just candidates -> number `elem` candidates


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

        -- Elimina el numero colocado de las celdas relacionadas.
        removeNumberFromPeers (cellPosition, candidates)
            | arePeers position cellPosition =
                (cellPosition, filter (/= number) candidates)

            | otherwise = (cellPosition, candidates)


-- Hay contradiccion si alguna casilla vacia se quedo sin candidatos.
hasContradiction :: CandidateState -> Bool
hasContradiction =
    any (null . snd)