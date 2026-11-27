module Sudoku.Board where

import Sudoku.Types

-- Crea un tablero de Sudoku vacio.
emptyBoard :: Board
emptyBoard = replicate boardSize (replicate boardSize Nothing)

-- Obtiene un elemento de una lista si el indice es valido.
safeIndex :: [a] -> Int -> Maybe a
safeIndex xs index
    | index < 0 = Nothing
    | otherwise =
        case drop index xs of
            []    -> Nothing
            (x:_) -> Just x

-- Obtiene una casilla del tablero.
getCell :: Board -> Int -> Int -> Maybe Cell
getCell board row col =
    case safeIndex board row of
        Nothing -> Nothing
        Just selectedRow -> safeIndex selectedRow col

-- Comprueba si un indice pertenece al rango 0..8.
isValidIndex :: Int -> Bool
isValidIndex index =
    index >= 0 && index < boardSize

-- Obtiene una fila del tablero.
getRow :: Board -> Int -> Maybe [Cell]
getRow board row
    | not (isValidIndex row) = Nothing
    | otherwise = safeIndex board row

-- Obtiene una columna del tablero.
getColumn :: Board -> Int -> Maybe [Cell]
getColumn board col
    | not (isValidIndex col) = Nothing
    | otherwise =
        sequence (map (\row -> safeIndex row col) board)

-- Obtiene el indice del bloque al que pertenece una casilla.
getBlockIndex :: Int -> Int -> Maybe Int
getBlockIndex row col
    | not (isValidIndex row) = Nothing
    | not (isValidIndex col) = Nothing
    | otherwise =
        Just ((row `div` 3) * 3 + (col `div` 3))

-- Obtiene un bloque 3x3 a partir de su indice.
getBlock :: Board -> Int -> Maybe [[Cell]]
getBlock board blockIndex
    | not (isValidIndex blockIndex) = Nothing
    | otherwise = do
        rows <- sequence
            [ safeIndex board row
            | row <- [startRow .. startRow + 2]
            ]

        blockRows <- mapM
            (\row -> sequence
                [ safeIndex row col
                | col <- [startColumn .. startColumn + 2]
                ]
            )
            rows

        return blockRows

    where
        startRow = (blockIndex `div` 3) * 3
        startColumn = (blockIndex `mod` 3) * 3

-- Obtiene el bloque al que pertenece una casilla.
getBlockAt :: Board -> Int -> Int -> Maybe [[Cell]]
getBlockAt board row col = do
    blockIndex <- getBlockIndex row col
    getBlock board blockIndex