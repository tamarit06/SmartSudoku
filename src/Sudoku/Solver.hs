module Sudoku.Solver
    (solve
    , solveWithTrace
    , solveTrace
    , tryCandidatesWithTrace
    , countSolutions
    , countSolutionsFrom
    , countCandidates
    ) where

import Sudoku.Types
import Sudoku.Board
import Sudoku.Candidates


-- Intenta resolver un tablero de Sudoku.
-- Devuelve solamente la solucion.
-- Es determinista: los candidatos se prueban en orden ascendente.
solve :: Board -> Maybe Board
solve board =
    fst (solveWithTrace board)


-- Resuelve un tablero y registra los pasos de la busqueda.
solveWithTrace :: Board -> (Maybe Board, [SolveStep])
solveWithTrace board
    | not (isValidBoard board) =
        (Nothing, [])

    | otherwise =
        solveTrace board


-- Realiza la busqueda recursiva y registra las decisiones.
solveTrace :: Board -> (Maybe Board, [SolveStep])
solveTrace board =
    case findEmptyCells board of
        [] ->
            (Just board, [])

        emptyCells ->
            case selectCell (getCellCandidates board emptyCells) of
                Nothing ->
                    (Nothing, [])

                Just (cell, candidates) ->
                    let (result, steps) =
                            tryCandidatesWithTrace board (cell, candidates)
                    in
                        (result, CellSelected cell candidates : steps)


-- Prueba los candidatos de una celda mediante backtracking,
-- registrando los intentos y los retrocesos.
tryCandidatesWithTrace
    :: Board
    -> (Position, [Int])
    -> (Maybe Board, [SolveStep])

-- No quedan candidatos por probar.
tryCandidatesWithTrace _ (_, []) =
    (Nothing, [])

-- Prueba el primer candidato.
tryCandidatesWithTrace board (position@(row, col), number : rest) =
    case applyMove board (Move row col number) of

        Nothing ->
            let (result, steps) =
                    tryCandidatesWithTrace board (position, rest)
            in
                ( result
                , attemptStep : (failureSteps ++ steps)
                )

        Just newBoard ->
            case solveTrace newBoard of

                -- El candidato conduce a una solucion.
                (Just solution, branchSteps) ->
                    ( Just solution
                    , attemptStep : branchSteps
                    )

                -- La rama no tiene solucion.
                (Nothing, branchSteps) ->
                    let (restResult, restSteps) =
                            tryCandidatesWithTrace board (position, rest)
                    in
                        ( restResult
                        , attemptStep
                            : (branchSteps ++ failureSteps ++ restSteps)
                        )
    where
        attemptStep =
            NumberTried position number

        failureSteps =
            [ DeadEnd position number
            , Backtrack position number
            ]


-- Cuenta las soluciones de un tablero.
-- Devuelve 0, 1 o 2 (2 significa dos o mas).
countSolutions :: Board -> Int
countSolutions board
    | not (isValidBoard board) = 0
    | otherwise = countSolutionsFrom board


-- Cuenta las soluciones desde el tablero actual.
countSolutionsFrom :: Board -> Int
countSolutionsFrom board =
    case findEmptyCells board of

        -- No quedan casillas vacias:
        -- hemos encontrado una solucion completa.
        [] ->
            1

        emptyCells ->
            case selectCell (getCellCandidates board emptyCells) of

                Nothing ->
                    0

                Just (position, candidates) ->
                    countCandidates board position candidates


-- Explora los candidatos de una casilla y cuenta
-- cuantas soluciones producen.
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
                        + countCandidates board (row, col) rest)