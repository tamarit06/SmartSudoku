module Sudoku.Solver where
import Sudoku.Types
import Sudoku.Board
import Data.List (minimumBy)
import Data.Ord (comparing)

-- Obtiene las posiciones de todas las casillas vacias.
findEmptyCells :: Board -> [(Int, Int)]
findEmptyCells board =
    [ (row, col)
    | row <- [0 .. boardSize - 1]
    , col <- [0 .. boardSize - 1]
    , getCell board row col == Just Nothing
    ]


getCandidates :: Board -> Int -> Int -> [Int]
getCandidates board row col =
    filter isCandidate [1 .. boardSize]
    where
        isCandidate number =
            isValidMove board (Move row col number)

-- Asocia cada casilla vacia con sus candidatos.
getCellCandidates :: Board -> [(Int, Int)] -> [((Int, Int), [Int])]
getCellCandidates board emptyCells =
    map getCandidatesForCell emptyCells
    where
        getCandidatesForCell (row, col) =
            ((row, col), getCandidates board row col)


-- Selecciona la celda con menor cantidad de candidatos.
-- En caso de empate, conserva la primera que aparece.
selectCell
    :: [((Int, Int), [Int])]
    -> Maybe ((Int, Int), [Int])
selectCell [] = Nothing
selectCell cells =
    Just (minimumBy (comparing (length . snd)) cells)



-- Intenta resolver un tablero de Sudoku.
-- Devuelve solamente la solucion.
solve :: Board -> Maybe Board
solve board =
    fst (solveWithTrace board)


-- Resuelve un tablero y registra los pasos de la busqueda.
solveWithTrace :: Board -> (Maybe Board, [SolveStep])
solveWithTrace board
    | not (isValidBoard board) = (Nothing, [])
    | otherwise = solveTrace board


-- Realiza la busqueda recursiva y registra las decisiones.
solveTrace :: Board -> (Maybe Board, [SolveStep])
solveTrace board =
    case findEmptyCells board of
        [] ->
            (Just board, [])

        emptyCells ->
            let cellCandidates =
                    getCellCandidates board emptyCells
            in
                case selectCell cellCandidates of
                    Nothing ->
                        (Nothing, [])

                    Just (cell, candidates) ->
                        let (result, steps) =
                                tryCandidatesWithTrace board (cell, candidates)

                            selectionStep =
                                CellSelected cell candidates
                        in
                            (result, selectionStep : steps)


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
tryCandidatesWithTrace
    board
    (position@(row, col), number : rest) =

    let attemptStep =
            NumberTried position number

    in
        case applyMove board (Move row col number) of

            Nothing ->
                let (result, steps) =
                        tryCandidatesWithTrace
                            board
                            (position, rest)

                    failureSteps =
                        [ DeadEnd position number
                        , Backtrack position number
                        ]

                in
                    ( result
                    , attemptStep : (failureSteps ++ steps)
                    )


            Just newBoard ->
                let (result, branchSteps) =
                        solveTrace newBoard

                in
                    case result of

                        -- El candidato conduce a una solucion.
                        Just solution ->
                            ( Just solution
                            , attemptStep : branchSteps
                            )


                        -- La rama no tiene solucion.
                        Nothing ->
                            let (restResult, restSteps) =
                                    tryCandidatesWithTrace
                                        board
                                        (position, rest)

                                failureSteps =
                                    [ DeadEnd position number
                                    , Backtrack position number
                                    ]

                            in
                                ( restResult
                                , attemptStep
                                    : (branchSteps
                                        ++ failureSteps
                                        ++ restSteps)
                                )
