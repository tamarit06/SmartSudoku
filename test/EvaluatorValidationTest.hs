
module Main where

import Control.Monad (forM)
import System.Exit (exitFailure)
import Text.Printf (printf)

import Sudoku.Types
import Sudoku.Evaluation.Evaluator (evaluate)
import Sudoku.Evaluation.Types
import Sudoku.Logic.Types


-- Convierte una cadena en una fila del Sudoku.
parseRow :: String -> [Cell]
parseRow = map parseCell
  where
    parseCell '0' = Nothing
    parseCell '.' = Nothing
    parseCell c   = Just (read [c])


parseBoard :: [String] -> Board
parseBoard = map parseRow


-- Solucion completa utilizada como referencia.
-- Los diez tableros conservan las pistas de esta solucion.
easy1 :: Board
easy1 = parseBoard
      [ "53..7...."
    , "6..195..."
    , ".98....6."
    , "8...6...3"
    , "4..8.3..1"
    , "7...2...6"
    , ".6....28."
    , "...419..5"
    , "....8..79"
    ]


medium1:: Board
medium1 = parseBoard
        [ "034070000"
        , "072100048"
        , "190040060"
        , "800760003"
        , "020050090"
        , "700004000"
        , "960037204"
        , "000419630"
        , "305006179"
        ]

medium2 :: Board
medium2 = parseBoard
    [ "......283"
    , "...4....9"
    , "..7......"
    , "143..6..."
    , "..8..7..."
    , ".9..8..3."
    , "..4.5.7.."
    , "5....24.."
    , ".1..6..5."
    ]





hard1 :: Board
hard1 = parseBoard
    [ "6.83....4"
    , "4.....296"
    , "..9......"
    , "...8..5.."
    , "..6......"
    , "..712...."
    , "....3.7.."
    , "....4..28"
    , "5....9.4."
    ]


-- Cada tablero tiene una dificultad esperada.
testCases :: [(String, Difficulty, Board)]
testCases =
    [ ("Easy 1", Easy, easy1)
    , ("Medium 1", Medium, medium1)
    , ("Medium 2", Medium, medium2)
    , ("Hard 1", Hard, hard1)
    ]


main :: IO ()
main = do
    putStrLn ""
    putStrLn "=========================================="
    putStrLn "       SMART SUDOKU - EVALUATOR TEST"
    putStrLn "       VALIDACION DE 10 SUDOKUS"
    putStrLn "=========================================="

    results <- forM testCases runTest

    let passed = length (filter id results)
        total = length results

    putStrLn "\n=========================================="
    putStrLn "                 RESUMEN"
    putStrLn "=========================================="

    printf "Pruebas correctas: %d/%d\n" passed total
    printf "Pruebas fallidas:  %d/%d\n" (total - passed) total

    if passed == total
        then putStrLn "RESULTADO: TODAS LAS PRUEBAS PASARON."
        else do
            putStrLn "RESULTADO: EXISTEN PRUEBAS FALLIDAS."
            exitFailure


runTest :: (String, Difficulty, Board) -> IO Bool
runTest (name, expected, board) = do
    putStrLn ""
    printf "Sudoku: %s\n" name
    printf "Dificultad esperada: %s\n" (show expected)

    case evaluate board of
        Left err -> do
            printf "ERROR: el evaluador rechazo el tablero: %s\n"
                (show err)
            return False

        Right result -> do
            let actual = evaluationDifficulty result
                correct = actual == Just expected

            printf "Dificultad obtenida: %s\n" (show actual)
            printf "Resultado logico:    %s\n"
                (show (evaluationOutcome result))
            printf "Tecnica mas avanzada: %s\n"
                (show (evaluationHardest result))
            printf "Puntuacion:           %d\n"
                (evaluationScore result)
            printf "Cantidad de pasos:    %d\n"
                (length (evaluationSteps result))

            if correct
                then do
                    putStrLn "RESULTADO: PASS"
                    return True
                else do
                    putStrLn "RESULTADO: FAIL"
                    return False
