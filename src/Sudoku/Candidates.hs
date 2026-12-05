module Sudoku.Candidates where
import Sudoku.Board
import Sudoku.Types
--obtiene candidatos a colocar en esa celda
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
-- Obtiene las posiciones de todas las casillas vacias.
findEmptyCells :: Board -> [(Int, Int)]
findEmptyCells board =
    [ (row, col)
    | row <- [0 .. boardSize - 1]
    , col <- [0 .. boardSize - 1]
    , getCell board row col == Just Nothing
    ]

