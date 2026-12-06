module Sudoku.Regions
    ( allPositions
    , getRowPositions
    , getColumnPositions
    , getBlockPositions
    , getPositionBlockIndex
    , allRegionPositions
    , arePeers
    , getPeers
    ) where

import Sudoku.Types


-- Todas las posiciones del tablero, fila por fila.
allPositions :: [Position]
allPositions =
    [ (row, col)
    | row <- [0 .. boardSize - 1]
    , col <- [0 .. boardSize - 1]
    ]


-- Obtiene las posiciones de una fila.
getRowPositions :: Int -> [Position]
getRowPositions row =
    [(row, col) | col <- [0 .. boardSize - 1]]


-- Obtiene las posiciones de una columna.
getColumnPositions :: Int -> [Position]
getColumnPositions col =
    [(row, col) | row <- [0 .. boardSize - 1]]


-- Obtiene las posiciones de un bloque.
getBlockPositions :: Int -> [Position]
getBlockPositions blockIndex =
    [ (row, col)
    | row <- [startRow .. startRow + 2]
    , col <- [startCol .. startCol + 2]
    ]
    where
        startRow = (blockIndex `div` 3) * 3
        startCol = (blockIndex `mod` 3) * 3


-- Obtiene el indice del bloque de una posicion.
getPositionBlockIndex :: Position -> Int
getPositionBlockIndex (row, col) =
    (row `div` 3) * 3 + (col `div` 3)


-- Las 27 regiones como listas de posiciones.
-- Orden: 9 filas, 9 columnas y 9 bloques.
-- El orden importa: findNakedPair devuelve la primera region
-- donde encuentra un par.
allRegionPositions :: [[Position]]
allRegionPositions =
    map getRowPositions indexes
        ++ map getColumnPositions indexes
        ++ map getBlockPositions indexes
    where
        indexes = [0 .. boardSize - 1]


-- Comprueba si dos posiciones comparten fila, columna o bloque.
arePeers :: Position -> Position -> Bool
arePeers first@(row, col) second@(otherRow, otherCol) =
    row == otherRow
        || col == otherCol
        || getPositionBlockIndex first == getPositionBlockIndex second


-- Posiciones relacionadas con una dada (sin incluirla a ella).
-- Para cualquier casilla del tablero son 20.
getPeers :: Position -> [Position]
getPeers position =
    [ other
    | other <- allPositions
    , other /= position
    , arePeers position other
    ]