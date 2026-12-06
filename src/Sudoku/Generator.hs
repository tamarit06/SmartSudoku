module Sudoku.Generator
    ( generateCompleteSudoku
    , generateSudoku
    , removeCells
    ) where

import Sudoku.Types
import Sudoku.Generator.Complete (generateCompleteSudoku)
import Sudoku.Generator.Removal (removeCells)
import Sudoku.Random (shuffleList)


-- Genera un Sudoku con una cantidad objetivo de casillas vacias.
-- Puede devolver menos casillas vacias que target: removeCells se
-- detiene cuando ninguna casilla restante se puede quitar sin perder
-- la unicidad de la solucion.
generateSudoku :: Int -> IO (Maybe Board)
generateSudoku target
    | target < 0 || target > boardSize * boardSize =
        pure Nothing

    | otherwise = do
        completeBoard <- generateCompleteSudoku

        case completeBoard of
            Nothing ->
                pure Nothing

            Just board -> do

                let positions =
                        [ (row, col)
                        | row <- [0 .. boardSize - 1]
                        , col <- [0 .. boardSize - 1]
                        ]

                shuffledPositions <- shuffleList positions

                let generatedBoard =
                        removeCells
                            board
                            shuffledPositions
                            target

                pure (Just generatedBoard)