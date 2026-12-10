
module Main where

import Control.Exception (evaluate)
import Control.Monad (forM)
import System.CPUTime (getCPUTime)
import System.Exit (exitFailure)
import Text.Printf (printf)

import Sudoku.Types
import Sudoku.Board
import Sudoku.Solver

-- Solucion completa de referencia.
solutionBoard :: Board
solutionBoard =
    map (map parseCell)
        [ "534678912"
        , "672195348"
        , "198342567"
        , "859761423"
        , "426853791"
        , "713924856"
        , "961537284"
        , "287419635"
        , "345286179"
        ]

parseCell :: Char -> Cell
parseCell '0' = Nothing
parseCell '.' = Nothing
parseCell c   = Just (read [c])

-- Divide una lista en filas de nueve elementos.
chunksOf9 :: [a] -> [[a]]
chunksOf9 [] = []
chunksOf9 xs =
    take 9 xs : chunksOf9 (drop 9 xs)

-- Construye un Sudoku eliminando una cantidad determinada
-- de pistas de la solucion de referencia.
--
-- El desplazamiento permite generar patrones diferentes
-- de casillas vacias.
makePuzzle :: Int -> Int -> Board
makePuzzle emptyCount offset =
    chunksOf9
        [ if index `elem` emptyPositions
            then Nothing
            else cell
        | (index, cell) <- zip [0..] (concat solutionBoard)
        ]
  where
    emptyPositions =
        [ (i * 20 + offset) `mod` 81
        | i <- [0 .. emptyCount - 1]
        ]

-- Diez casos con diferentes cantidades de casillas vacias.
testCases :: [(Int, Int)]
testCases =
    [ (30, 0)
    , (33, 7)
    , (36, 14)
    , (39, 21)
    , (42, 28)
    , (45, 35)
    , (48, 42)
    , (51, 49)
    , (54, 56)
    , (57, 63)
    ]

main :: IO ()
main = do
    putStrLn ""
    putStrLn "=========================================="
    putStrLn "       SMART SUDOKU - SOLVER TEST"
    putStrLn "       VALIDACION DE 10 SUDOKUS"
    putStrLn "=========================================="
    putStrLn ""
    putStrLn "Se comprobara:"
    putStrLn "- Existencia de una solucion."
    putStrLn "- Tablero completo."
    putStrLn "- Tablero valido."
    putStrLn "- Conservacion de las pistas originales."
    putStrLn "- Tiempo de resolucion."
    putStrLn ""
    putStrLn "La prueba utiliza solve, sin generar trazas."
    putStrLn ""

    results <- forM (zip [1..] testCases) $ \(number, (emptyCount, offset)) ->
        runTest number emptyCount offset

    let passed = length (filter id results)
        total = length results

    putStrLn ""
    putStrLn "=========================================="
    putStrLn "                 RESUMEN"
    putStrLn "=========================================="
    printf "Pruebas correctas: %d/%d\n" passed total
    printf "Pruebas fallidas:  %d/%d\n" (total - passed) total

    if passed == total
        then putStrLn "RESULTADO: TODAS LAS PRUEBAS PASARON."
        else do
            putStrLn "RESULTADO: EXISTEN PRUEBAS FALLIDAS."
            exitFailure

runTest :: Int -> Int -> Int -> IO Bool
runTest number emptyCount offset = do
    let puzzle = makePuzzle emptyCount offset

    putStrLn ""
    printf "Sudoku %02d (%d casillas vacias)\n" number emptyCount

    if not (isValidBoard puzzle)
        then do
            putStrLn "  ERROR: el tablero inicial no es valido."
            return False
        else do
            start <- getCPUTime

            let result = solve puzzle

            -- Fuerza la evaluacion de la solucion para medir
            -- el tiempo real de resolucion y no solo su construccion.
            checksum <- evaluate (maybe 0 boardChecksum result)

            end <- getCPUTime

            let elapsed = fromIntegral (end - start) / 1.0e12 :: Double

            case result of
                Nothing -> do
                    putStrLn "  FAIL: el solver no encontro solucion."
                    printf "  Tiempo: %.6f segundos\n" elapsed
                    return False

                Just solved -> do
                    let complete = isComplete solved
                        valid = isValidBoard solved
                        cluesPreserved = preservesClues puzzle solved

                        passed = complete && valid && cluesPreserved

                    printf "  Solucion encontrada: SI\n"
                    printf "  Tablero completo:    %s\n" (show complete)
                    printf "  Tablero valido:      %s\n" (show valid)
                    printf "  Pistas conservadas:  %s\n" (show cluesPreserved)
                    printf "  Tiempo:              %.6f segundos\n" elapsed

                    -- Se utiliza el checksum para asegurar que
                    -- el resultado fue evaluado completamente.
                    checksum `seq` return ()

                    if passed
                        then do
                            putStrLn "  RESULTADO: PASS"
                            return True
                        else do
                            putStrLn "  RESULTADO: FAIL"
                            return False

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
