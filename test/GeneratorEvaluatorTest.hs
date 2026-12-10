
module Main where

import Control.Monad (replicateM)
import System.Exit (exitFailure)

import Sudoku.Types
import Sudoku.Generator (generateSudokuWithSolution)
import Sudoku.Evaluation.Evaluator (evaluate)
import Sudoku.Evaluation.Types
import System.Random (randomRIO)

-- Configuración del test

numberOfSudokus :: Int
numberOfSudokus = 20

minimumEmptyCells :: Int
minimumEmptyCells = 50

maximumEmptyCells :: Int
maximumEmptyCells = 70


-- Cuenta las casillas vacías de un tablero.

countEmptyCells :: Board -> Int
countEmptyCells = length . filter (== Nothing) . concat


-- Genera un sudoku con una cantidad aleatoria dentro del rango.

generateTestSudoku :: IO (Maybe Board)
generateTestSudoku = do
    target <- randomEmptyCells
    result <- generateSudokuWithSolution target

    case result of
        Nothing -> pure Nothing
        Just (_, puzzle) -> pure (Just puzzle)


-- Selecciona una cantidad aleatoria de casillas vacías.

randomEmptyCells :: IO Int
randomEmptyCells =
    randomRIO (minimumEmptyCells, maximumEmptyCells)


-- Genera todos los sudokus del test.

generateSudokus :: IO [Board]
generateSudokus =
    replicateM numberOfSudokus generateOne
  where
    generateOne = do
        result <- generateTestSudoku

        case result of
            Just board -> pure board
            Nothing -> do
                putStrLn "No se pudo generar el sudoku. Reintentando..."
                generateOne


-- Convierte el nivel en un texto para mostrarlo.

difficultyName :: Maybe Difficulty -> String
difficultyName (Just Easy)   = "Easy"
difficultyName (Just Medium) = "Medium"
difficultyName (Just Hard)   = "Hard"
difficultyName Nothing      = "No clasificado"


-- Imprime un tablero de sudoku.

printBoard :: Board -> IO ()
printBoard board =
    mapM_ printRow board
  where
    printRow row =
        putStrLn (unwords (map showCell row))

    showCell Nothing  = "."
    showCell (Just n) = show n


-- Evalúa e imprime un sudoku junto a su nivel.

evaluateAndPrint :: Int -> Board -> IO (Maybe Difficulty)
evaluateAndPrint index board = do
    putStrLn ""
    putStrLn ("========== Sudoku " ++ show index ++ " ==========")

    printBoard board

    case evaluate board of
        Left err -> do
            putStrLn ("Nivel: Error de evaluación (" ++ show err ++ ")")
            pure Nothing

        Right result -> do
            let difficulty = evaluationDifficulty result

            putStrLn ""
            putStrLn ("Nivel: " ++ difficultyName difficulty)
            putStrLn ("Casillas vacías: " ++ show (countEmptyCells board))

            pure difficulty


-- Imprime el resumen de los niveles obtenidos.

printSummary :: [Maybe Difficulty] -> IO ()
printSummary difficulties = do
    putStrLn ""
    putStrLn "========== RESUMEN =========="
    putStrLn ("Sudokus generados: " ++ show (length difficulties))
    putStrLn ("Easy:   " ++ show (count Easy difficulties))
    putStrLn ("Medium: " ++ show (count Medium difficulties))
    putStrLn ("Hard:   " ++ show (count Hard difficulties))
    putStrLn ("Sin clasificar: " ++ show (length (filter (== Nothing) difficulties)))

  where
    count difficulty =
        length . filter (== Just difficulty)


-- Ejecución principal.

main :: IO ()
main = do
    putStrLn "GENERADOR + EVALUADOR DE SUDOKU"
    putStrLn "================================"

    sudokus <- generateSudokus

    results <- sequence
        [ evaluateAndPrint index board
        | (index, board) <- zip [1..] sudokus
        ]

    printSummary results
