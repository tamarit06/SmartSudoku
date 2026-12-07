module Sudoku.Candidates
    ( getCandidates
    , getCellCandidates
    , findEmptyCells
    ,selectCell
    ) where

import Sudoku.Board
import Sudoku.Regions
import Sudoku.Types
import Data.List (minimumBy)
import Data.Ord (comparing)


-- Selecciona la celda con menor cantidad de candidatos.
-- En caso de empate, conserva la primera que aparece.
selectCell
    :: [((Int, Int), [Int])]
    -> Maybe ((Int, Int), [Int])
selectCell [] = Nothing
selectCell cells =
    Just (minimumBy (comparing (length . snd)) cells)



-- Obtiene los candidatos a colocar en una casilla: los numeros del 1 al 9
-- que no aparecen en su fila, su columna ni su bloque.
-- Devuelve lista vacia si la casilla esta ocupada o fuera de rango.
getCandidates :: Board -> Int -> Int -> [Int]
getCandidates board row col
    | getCell board row col /= Just Nothing = []
    | otherwise =
        [ number
        | number <- [1 .. boardSize]
        , number `notElem` usedNumbers
        ]
    where
        usedNumbers =
            [ number
            | (peerRow, peerCol) <- peerPositions
            , Just (Just number) <- [getCell board peerRow peerCol]
            ]

        peerPositions =
            getRowPositions row
                ++ getColumnPositions col
                ++ getBlockPositions (getPositionBlockIndex (row, col))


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