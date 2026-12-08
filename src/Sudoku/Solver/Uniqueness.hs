module Sudoku.Solver.Uniqueness 
(
    countSolutions
    ,countSolutionsFrom
    ,countCandidates
)where
import Sudoku.Types 
import Sudoku.Board
import Sudoku.Candidates


-- Cuenta las soluciones de un tablero.
-- Devuelve 0, 1 o 2 (2 significa dos o más).
countSolutions :: Board -> Int
countSolutions board
    | not (isValidBoard board) = 0
    | otherwise = countSolutionsFrom board


-- Cuenta las soluciones desde el tablero actual.
countSolutionsFrom :: Board -> Int
countSolutionsFrom board =
    case findEmptyCells board of

        -- No quedan casillas vacías:
        -- hemos encontrado una solución completa.
        [] ->
            1

        emptyCells ->
            let cellCandidates =
                    getCellCandidates board emptyCells
            in
                case selectCell cellCandidates of

                    Nothing ->
                        0

                    Just (position, candidates) ->
                        countCandidates
                            board
                            position
                            candidates


-- Explora los candidatos de una casilla y cuenta
-- cuántas soluciones producen.
countCandidates
    :: Board
    -> Position
    -> [Int]
    -> Int

-- No quedan candidatos por probar.
countCandidates _ _ [] =
    0

-- Prueba el siguiente candidato.
countCandidates board (row, col) (number : rest) =

    let branchCount =
            case applyMove board (Move row col number) of

                Nothing ->
                    0

                Just newBoard ->
                    countSolutionsFrom newBoard

    in
        if branchCount >= 2
            then 2
            else
                min 2
                    (branchCount
                        + countCandidates
                            board
                            (row, col)
                            rest)