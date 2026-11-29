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
solve :: Board -> Maybe Board
solve board
    | not (isValidBoard board) = Nothing
    | otherwise =
        case findEmptyCells board of
            [] -> Just board

            emptyCells ->
                let cellCandidates =
                        getCellCandidates board emptyCells
                in
                    case selectCell cellCandidates of
                        Nothing -> Nothing

                        Just (cell, candidates) ->
                            tryCandidates board (cell, candidates)


-- Prueba los candidatos de una celda mediante backtracking.
tryCandidates :: Board -> ((Int, Int), [Int]) -> Maybe Board

-- No quedan candidatos por probar.
tryCandidates _ (_, []) = Nothing

-- Prueba el primer candidato.
tryCandidates board ((row, col), (number : rest)) =
    case applyMove board (Move row col number) of
        Nothing ->
            tryCandidates board ((row, col), rest)

        Just newBoard ->
            case solve newBoard of
                Just solution -> Just solution

                Nothing ->
                    tryCandidates board ((row, col), rest)
