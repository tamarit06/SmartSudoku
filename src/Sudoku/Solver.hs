module Sudoku.Solver where
import Sudoku.Types
import Sudoku.Board
import Data.List (minimumBy)
import Data.Ord (comparing)
import System.Random (randomRIO)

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

solve :: Board -> IO (Maybe Board)
solve board = do
    (result, _) <- solveWithTrace board
    pure result



-- Resuelve un tablero y registra los pasos de la busqueda.

solveWithTrace :: Board -> IO (Maybe Board, [SolveStep])
solveWithTrace board
    | not (isValidBoard board) =
        pure (Nothing, [])

    | otherwise =
        solveTrace board



-- Realiza la busqueda recursiva y registra las decisiones.

solveTrace :: Board -> IO (Maybe Board, [SolveStep])
solveTrace board =
    case findEmptyCells board of
        [] ->
            pure (Just board, [])

        emptyCells ->
            let cellCandidates =
                    getCellCandidates board emptyCells
            in
                case selectCell cellCandidates of
                    Nothing ->
                        pure (Nothing, [])

                    Just (cell, candidates) -> do
                        shuffledCandidates <-
                            shuffleList candidates

                        (result, steps) <-
                            tryCandidatesWithTrace
                                board
                                (cell, shuffledCandidates)

                        let selectionStep =
                                CellSelected cell candidates

                        pure
                            ( result
                            , selectionStep : steps
                            )


-- Prueba los candidatos de una celda mediante backtracking,
-- registrando los intentos y los retrocesos.

tryCandidatesWithTrace
    :: Board
    -> (Position, [Int])
    -> IO (Maybe Board, [SolveStep])

-- No quedan candidatos por probar.
tryCandidatesWithTrace _ (_, []) =
    pure (Nothing, [])

-- Prueba el primer candidato.
tryCandidatesWithTrace
    board
    (position@(row, col), number : rest) = do

        let attemptStep =
                NumberTried position number

        case applyMove board (Move row col number) of

            Nothing -> do
                (result, steps) <-
                    tryCandidatesWithTrace
                        board
                        (position, rest)

                let failureSteps =
                        [ DeadEnd position number
                        , Backtrack position number
                        ]

                pure
                    ( result
                    , attemptStep : (failureSteps ++ steps)
                    )

            Just newBoard -> do
                (result, branchSteps) <-
                    solveTrace newBoard

                case result of

                    -- El candidato conduce a una solución.
                    Just solution ->
                        pure
                            ( Just solution
                            , attemptStep : branchSteps
                            )

                    -- La rama no tiene solución.
                    Nothing -> do
                        (restResult, restSteps) <-
                            tryCandidatesWithTrace
                                board
                                (position, rest)

                        let failureSteps =
                                [ DeadEnd position number
                                , Backtrack position number
                                ]

                        pure
                            ( restResult
                            , attemptStep
                                : (branchSteps
                                    ++ failureSteps
                                    ++ restSteps)
                            )


-- Mezcla aleatoriamente los elementos de una lista.
shuffleList :: [a] -> IO [a]
shuffleList [] = pure []

shuffleList elements = do
    index <- randomRIO (0, length elements - 1)

    let (before, selected : after) =
            splitAt index elements

    rest <- shuffleList (before ++ after)

    pure (selected : rest)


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