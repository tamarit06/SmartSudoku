
module Sudoku.Generator
    ( generateCompleteSudoku
    , generateSudoku
    , removeCells
    ) where

import Sudoku.Types
import Sudoku.Board (emptyBoard, getCell, setCell)
import Sudoku.Candidates
import Sudoku.Solver
    ( solve
    )
import Sudoku.Random
import Sudoku.Solver.Uniqueness

-- Genera un Sudoku completo y válido.
generateCompleteSudoku :: IO (Maybe Board)
generateCompleteSudoku =
    solve emptyBoard


-- Genera un Sudoku con una cantidad objetivo
-- de casillas vacías.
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


-- Elimina números conservando la solución única.
removeCells :: Board -> [Position] -> Int -> Board

removeCells board _ target
    | length (findEmptyCells board) >= target =
        board

removeCells board [] _ =
    board

removeCells board (position@(row, col) : rest) target =
    case getCell board row col of

        Just (Just _) ->
            case setCell board row col Nothing of

                Just candidateBoard ->
                    if countSolutions candidateBoard == 1
                        then removeCells candidateBoard rest target
                        else removeCells board rest target

                Nothing ->
                    removeCells board rest target

        _ ->
            removeCells board rest target
