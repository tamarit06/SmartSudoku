module Sudoku.Generator.Complete
    ( generateCompleteSudoku
    ) where

import Sudoku.Types
import Sudoku.Board (emptyBoard, applyMove)
import Sudoku.Candidates (findEmptyCells, getCellCandidates,selectCell)
import Sudoku.Random (shuffleList)



-- Genera un Sudoku completo y valido de forma aleatoria.
generateCompleteSudoku :: IO (Maybe Board)
generateCompleteSudoku =
    fillRandomly emptyBoard


-- Rellena el tablero por backtracking, probando los candidatos
-- de cada casilla en orden aleatorio.
fillRandomly :: Board -> IO (Maybe Board)
fillRandomly board =
    case findEmptyCells board of

        -- No quedan casillas vacias: tablero completo.
        [] ->
            pure (Just board)

        emptyCells ->
            case selectCell (getCellCandidates board emptyCells) of

                Nothing ->
                    pure Nothing

                Just (position, candidates) -> do
                    shuffledCandidates <- shuffleList candidates
                    tryCandidates board position shuffledCandidates


-- Prueba los candidatos de una casilla; si una rama falla, retrocede
-- y prueba el siguiente.
tryCandidates :: Board -> Position -> [Int] -> IO (Maybe Board)

-- No quedan candidatos por probar.
tryCandidates _ _ [] =
    pure Nothing

tryCandidates board position@(row, col) (number : rest) =
    case applyMove board (Move row col number) of

        Nothing ->
            tryCandidates board position rest

        Just newBoard -> do
            result <- fillRandomly newBoard

            case result of
                Just solution ->
                    pure (Just solution)

                Nothing ->
                    tryCandidates board position rest