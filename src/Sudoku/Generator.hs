module Sudoku.Generator
    ( generateCompleteSudoku
    , generateSudoku
    , generateSudokuWithSolution
    , removeCells
    ) where

import Sudoku.Types
    ( Board
    , boardSize
    )

import Sudoku.Generator.Complete
    ( generateCompleteSudoku
    )

import Sudoku.Generator.Removal
    ( removeCells
    )

import Sudoku.Random
    ( shuffleList
    )


-- | Genera un Sudoku con una cantidad objetivo
-- de casillas vacias.
--
-- Puede devolver menos casillas vacias que target:
-- removeCells se detiene cuando ninguna casilla restante
-- se puede quitar sin perder la unicidad de la solucion.
generateSudoku :: Int -> IO (Maybe Board)
generateSudoku target = do

    result <- generateSudokuWithSolution target

    pure $
        case result of
            Nothing ->
                Nothing

            Just (_, puzzle) ->
                Just puzzle


-- | Genera un Sudoku conservando tanto la solucion
-- completa como el tablero con pistas eliminadas.
--
-- Devuelve:
--   (solution, puzzle)
--
-- solution: tablero completamente resuelto.
-- puzzle: tablero generado con la cantidad objetivo
--         de casillas vacias y solucion unica.
generateSudokuWithSolution
    :: Int
    -> IO (Maybe (Board, Board))

generateSudokuWithSolution target
    | target < 0 || target > boardSize * boardSize =
        pure Nothing

    | otherwise = do

        completeResult <- generateCompleteSudoku

        case completeResult of

            Nothing ->
                pure Nothing

            Just solution -> do

                shuffledPositions <- shuffleList allPositions

                let puzzle =
                        removeCells
                            solution
                            shuffledPositions
                            target

                pure (Just (solution, puzzle))

  where
    allPositions =
        [ (row, col)
        | row <- [0 .. boardSize - 1]
        , col <- [0 .. boardSize - 1]
        ]


-- | Reexporta la funcion original de eliminacion.
-- Se mantiene disponible desde Sudoku.Generator.
