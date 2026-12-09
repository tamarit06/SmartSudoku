
module Main where

import Sudoku.Types
    ( Board
    , Cell
    , boardSize
    )

import Sudoku.Board
    ( isValidBoard
    , getCell
    , getRow
    , getColumn
    , getBlockAt
    , setCell
    )

import Sudoku.Generator
    ( generateSudokuWithSolution
    )

-- =========================================================
-- CONFIGURACION
-- =========================================================

-- Diferentes objetivos de casillas vacias.
targetEmptyCells :: [Int]
targetEmptyCells = [30, 35, 40, 45, 50]

-- Cantidad de generaciones por cada objetivo.
generationsPerTarget :: Int
generationsPerTarget = 2

-- =========================================================
-- UTILIDADES
-- =========================================================

-- Comprueba que el tablero este completamente lleno.
isCompleteBoard :: Board -> Bool
isCompleteBoard =
    all (all (/= Nothing))

-- Cuenta las casillas vacias.
countEmptyCells :: Board -> Int
countEmptyCells =
    length . filter (== Nothing) . concat

-- Comprueba que el Sudoku generado conserve
-- todos los numeros de la solucion original.
preservesClues :: Board -> Board -> Bool
preservesClues solution puzzle =
    and
        [ case getCell puzzle row col of
            Just Nothing ->
                True

            Just value ->
                getCell solution row col == Just value

            Nothing ->
                False
        | row <- [0 .. boardSize - 1]
        , col <- [0 .. boardSize - 1]
        ]

-- =========================================================
-- VERIFICACION DE UNICIDAD
-- =========================================================

-- Comprueba si un numero puede colocarse en una casilla.
canPlace :: Board -> Int -> Int -> Int -> Bool
canPlace board row col number =
    case
        ( getRow board row
        , getColumn board col
        , getBlockAt board row col
        )
    of
        (Just currentRow, Just currentColumn, Just block) ->
            let value = Just number
            in
                value `notElem` currentRow
                && value `notElem` currentColumn
                && value `notElem` block

        _ ->
            False

-- Busca la primera casilla vacia.
findEmptyCell :: Board -> Maybe (Int, Int)
findEmptyCell board =
    case
        [ (row, col)
        | row <- [0 .. boardSize - 1]
        , col <- [0 .. boardSize - 1]
        , getCell board row col == Just Nothing
        ]
    of
        [] ->
            Nothing

        position : _ ->
            Just position

-- Cuenta las soluciones utilizando backtracking.
-- Se detiene al encontrar dos soluciones.
countSolutions :: Board -> Int
countSolutions board
    | not (isValidBoard board) = 0

    | otherwise =
        case findEmptyCell board of

            Nothing ->
                if isCompleteBoard board then 1 else 0

            Just (row, col) ->
                min 2 $
                    sum
                        [ case setCell board row col (Just number) of
                            Nothing ->
                                0

                            Just newBoard ->
                                countSolutions newBoard

                        | number <- [1 .. boardSize]
                        , canPlace board row col number
                        ]

-- =========================================================
-- PRUEBA DE UNA GENERACION
-- =========================================================

runGenerationTest :: Int -> Int -> IO Bool
runGenerationTest target repetition = do

    putStrLn ""
    putStrLn "------------------------------------------"
    putStrLn $
        "Objetivo: " ++ show target
        ++ " casillas vacias | Generacion: "
        ++ show repetition
    putStrLn "------------------------------------------"

    result <- generateSudokuWithSolution target

    case result of

        Nothing -> do
            putStrLn "[ERROR] No se pudo generar el Sudoku."
            pure False

        Just (solution, puzzle) -> do

            let validSolution =
                    isValidBoard solution
                    && isCompleteBoard solution

            let validPuzzle =
                    isValidBoard puzzle

            let cluesPreserved =
                    preservesClues solution puzzle

            let emptyCells =
                    countEmptyCells puzzle

            let correctRemoval =
                    emptyCells <= target

            putStrLn ""
            putStrLn "RESULTADOS:"

            printResult
                "La solucion completa es valida"
                validSolution

            printResult
                "El tablero generado es valido"
                validPuzzle

            printResult
                "Se conservan las pistas originales"
                cluesPreserved

            printResult
                "No se supera el objetivo de casillas vacias"
                correctRemoval

            putStrLn $
                "Casillas vacias solicitadas: "
                ++ show target

            putStrLn $
                "Casillas vacias obtenidas: "
                ++ show emptyCells

            putStrLn ""
            putStrLn "COMPROBANDO UNICIDAD..."

            let solutions =
                    countSolutions puzzle

            putStrLn $
                "Soluciones encontradas: "
                ++ show solutions

            let uniqueSolution =
                    solutions == 1

            printResult
                "El Sudoku tiene solucion unica"
                uniqueSolution

            let allPassed =
                    validSolution
                    && validPuzzle
                    && cluesPreserved
                    && correctRemoval
                    && uniqueSolution

            printResult
                "Resultado de esta generacion"
                allPassed

            pure allPassed

-- =========================================================
-- PRUEBAS DE OBJETIVOS INVALIDOS
-- =========================================================

testInvalidTargets :: IO Bool
testInvalidTargets = do

    putStrLn ""
    putStrLn "=========================================="
    putStrLn " PRUEBAS DE OBJETIVOS INVALIDOS"
    putStrLn "=========================================="

    negativeResult <- generateSudokuWithSolution (-1)

    excessiveResult <-
        generateSudokuWithSolution (boardSize * boardSize + 1)

    let rejectsNegative =
            case negativeResult of
                Nothing -> True
                Just _  -> False

    let rejectsExcessive =
            case excessiveResult of
                Nothing -> True
                Just _  -> False

    printResult
        "Rechaza un objetivo negativo"
        rejectsNegative

    printResult
        "Rechaza un objetivo superior a 81"
        rejectsExcessive

    pure (rejectsNegative && rejectsExcessive)

-- =========================================================
-- PRUEBA PRINCIPAL
-- =========================================================

main :: IO ()
main = do

    putStrLn ""
    putStrLn "=========================================="
    putStrLn " VALIDACION DEL GENERADOR CON BACKTRACKING"
    putStrLn "=========================================="

    generationResults <-
        mapM
            (\(target, repetition) ->
                runGenerationTest target repetition
            )
            [ (target, repetition)
            | target <- targetEmptyCells
            , repetition <- [1 .. generationsPerTarget]
            ]

    invalidTargetsPassed <-
        testInvalidTargets

    let successfulGenerations =
            length (filter id generationResults)

    let totalGenerations =
            length generationResults

    let allGenerationsPassed =
            and generationResults

    let allPassed =
            allGenerationsPassed && invalidTargetsPassed

    putStrLn ""
    putStrLn "=========================================="
    putStrLn " RESUMEN GENERAL"
    putStrLn "=========================================="

    putStrLn $
        "Generaciones superadas: "
        ++ show successfulGenerations
        ++ " / "
        ++ show totalGenerations

    printResult
        "Todas las generaciones fueron correctas"
        allGenerationsPassed

    printResult
        "Los objetivos invalidos fueron rechazados"
        invalidTargetsPassed

    putStrLn ""

    if allPassed
        then do
            putStrLn "=========================================="
            putStrLn " TODAS LAS PRUEBAS SUPERADAS"
            putStrLn "=========================================="
        else do
            putStrLn "=========================================="
            putStrLn " EXISTEN PRUEBAS FALLIDAS"
            putStrLn "=========================================="
            fail "Generator validation failed"

-- =========================================================
-- PRESENTACION DE RESULTADOS
-- =========================================================

printResult :: String -> Bool -> IO ()
printResult description passed =
    putStrLn $
        (if passed then "[OK] " else "[ERROR] ")
        ++ description
