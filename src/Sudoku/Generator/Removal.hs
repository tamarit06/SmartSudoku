module Sudoku.Generator.Removal
    ( removeCells
    ) where

import Sudoku.Types
import Sudoku.Board (getCell, setCell)
import Sudoku.Candidates (findEmptyCells)
import Sudoku.Solver (countSolutions)


-- Elimina numeros conservando la solucion unica.
-- Recorre las posiciones dadas y se detiene cuando alcanza
-- la cantidad objetivo de casillas vacias o se acaban las posiciones.
removeCells :: Board -> [Position] -> Int -> Board

removeCells board _ target
    | length (findEmptyCells board) >= target =
        board

removeCells board [] _ =
    board

removeCells board ((row, col) : rest) target =
    case getCell board row col of

        Just (Just _) ->
            case setCell board row col Nothing of

                Just candidateBoard ->
                    if countSolutions candidateBoard == 1
                        then removeCells candidateBoard rest target
                        else removeCells board rest target

                Nothing ->
                    removeCells board rest target

        _ ->
            removeCells board rest target