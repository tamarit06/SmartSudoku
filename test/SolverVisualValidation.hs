
module Main where

import Control.Exception (evaluate)
import Control.Monad (when)
import Data.List (intercalate)
import System.CPUTime (getCPUTime)
import System.IO (hFlush, stdout)
import Text.Printf (printf)

import Sudoku.Types
import Sudoku.Board
import Sudoku.Solver

-- Sudoku de prueba.
-- El punto representa una celda vacía.
puzzle :: Board
puzzle =
    map (map parseCell)
        [ "530070000"
        , "600195000"
        , "098000060"
        , "800060003"
        , "400803001"
        , "700020006"
        , "060000280"
        , "000419005"
        , "000080079"
        ]

parseCell :: Char -> Cell
parseCell '0' = Nothing
parseCell '.' = Nothing
parseCell c   = Just (read [c])

main :: IO ()
main = do
    putStrLn ""
    putStrLn "======================================"
    putStrLn "       SMART SUDOKU - SOLVER"
    putStrLn "       VISUAL VALIDATION"
    putStrLn "======================================"
    putStrLn ""
    putStrLn "Sudoku inicial:"
    renderBoard puzzle Nothing

    if not (isValidBoard puzzle)
        then putStrLn "ERROR: el tablero inicial no es valido."
        else do
            putStrLn ""
            putStrLn "Presiona Enter para comenzar..."
            _ <- getLine

            start <- getCPUTime
            let (solution, steps) = solveWithTrace puzzle

            -- Fuerza la evaluación del resultado y de la traza
            -- antes de detener el cronómetro.
            _ <- evaluate (length steps + maybe 0 boardChecksum solution)
            end <- getCPUTime

            let elapsed = fromIntegral (end - start) / 1.0e12 :: Double

            putStrLn ""
            putStrLn "======================================"
            putStrLn "       EJECUCION DEL SOLVER"
            putStrLn "======================================"

            finalBoard <- replaySteps puzzle steps

            putStrLn ""
            putStrLn "======================================"
            putStrLn "       RESULTADO FINAL"
            putStrLn "======================================"

            case solution of
                Nothing -> do
                    putStrLn "El solver no encontro una solucion."
                    putStrLn $ "Pasos registrados: " ++ show (length steps)

                Just solvedBoard -> do
                    putStrLn "Solucion obtenida:"
                    renderBoard solvedBoard Nothing

                    putStrLn ""
                    putStrLn $ "Tablero completo: " ++ show (isComplete solvedBoard)
                    putStrLn $ "Tablero valido: " ++ show (isValidBoard solvedBoard)
                    putStrLn $ "Pistas originales conservadas: "
                        ++ show (preservesClues puzzle solvedBoard)
                    putStrLn $ "Tiempo de ejecucion: " ++ show elapsed ++ " segundos"
                    putStrLn $ "Eventos registrados: " ++ show (length steps)

                    when (isComplete solvedBoard
                          && isValidBoard solvedBoard
                          && preservesClues puzzle solvedBoard) $
                        putStrLn "VALIDACION CORRECTA: el solver resolvio el Sudoku."

-- Reproduce los eventos de la traza sobre una copia del tablero.
replaySteps :: Board -> [SolveStep] -> IO Board
replaySteps board [] = return board

replaySteps board (step:rest) = do
    putStrLn ""
    showStep step

    let (newBoard, selected) = applyStep board step

    renderBoard newBoard selected

    putStrLn ""
    putStr "Presiona Enter para continuar..."
    hFlush stdout
    _ <- getLine

    replaySteps newBoard rest

-- Traduce cada evento del solver a un cambio visual.
applyStep :: Board -> SolveStep -> (Board, Maybe Position)
applyStep board step =
    case step of
        CellSelected position candidates ->
            (board, Just position)

        NumberTried (row, col) number ->
            case applyMove board (Move row col number) of
                Just newBoard -> (newBoard, Just (row, col))
                Nothing       -> (board, Just (row, col))

        DeadEnd (row, col) number ->
            (board, Just (row, col))

        Backtrack (row, col) number ->
            (clearCell board row col Nothing, Just (row, col))

showStep :: SolveStep -> IO ()
showStep step =
    case step of
        CellSelected (row, col) candidates -> do
            putStrLn "[MRV] Seleccion de celda"
            putStrLn $ "Celda: (" ++ show row ++ ", " ++ show col ++ ")"
            putStrLn $ "Candidatos disponibles: " ++ show candidates

        NumberTried (row, col) number -> do
            putStrLn "[INTENTO] Probando un numero"
            putStrLn $ "Numero: " ++ show number
            putStrLn $ "Posicion: (" ++ show row ++ ", " ++ show col ++ ")"

        DeadEnd (row, col) number -> do
            putStrLn "[DEAD END] La rama no conduce a una solucion"
            putStrLn $ "Posicion: (" ++ show row ++ ", " ++ show col ++ ")"
            putStrLn $ "Numero que produjo el fallo: " ++ show number

        Backtrack (row, col) number -> do
            putStrLn "[BACKTRACK] Retrocediendo"
            putStrLn $ "Se deshace el intento de colocar "
                ++ show number ++ " en (" ++ show row ++ ", " ++ show col ++ ")"

-- Actualiza una celda sin modificar el tablero original.
clearCell :: Board -> Int -> Int -> Cell -> Board
clearCell board row col value =
    [ if r == row
        then [ if c == col then value else cell
             | (c, cell) <- zip [0..] currentRow
             ]
        else currentRow
    | (r, currentRow) <- zip [0..] board
    ]

-- Dibuja el tablero y resalta la celda seleccionada.
renderBoard :: Board -> Maybe Position -> IO ()
renderBoard board selected = do
    putStrLn "+-------+-------+-------+"

    mapM_ renderRow (zip [0..] board)

    putStrLn "+-------+-------+-------+"
  where
    renderRow (rowIndex, row) = do
        let cells = concat
                [ renderCell rowIndex col value
                | (col, value) <- zip [0..] row
                ]

        putStrLn $ "|" ++ cells ++ "|"

        when ((rowIndex + 1) `mod` 3 == 0) $
            putStrLn "+-------+-------+-------+"

    renderCell rowIndex col value =
        let content = maybe "." show value
            isSelected = selected == Just (rowIndex, col)
        in if isSelected
            then "{" ++ content ++ "}"
            else " " ++ content ++ " "

isComplete :: Board -> Bool
isComplete = all (all (/= Nothing))


preservesClues :: Board -> Board -> Bool
preservesClues original solved =
    and
        [ case originalValue of
            Nothing -> True
            Just number -> solvedValue == Just number
        | (originalRow, solvedRow) <- zip original solved
        , (originalValue, solvedValue) <- zip originalRow solvedRow
        ]


boardChecksum :: Board -> Int
boardChecksum =
    sum . map (sum . map (maybe 0 id))

