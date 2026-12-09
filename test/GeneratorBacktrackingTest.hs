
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

targetEmptyCells :: Int
targetEmptyCells = 40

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
-- PRUEBA PRINCIPAL
-- =========================================================

main :: IO ()
main = do

    putStrLn ""
    putStrLn "=========================================="
    putStrLn " TEST: GENERADOR CON BACKTRACKING"
    putStrLn "=========================================="

    result <- generateSudokuWithSolution targetEmptyCells

    case result of

        Nothing -> do
            putStrLn "[FALLO] No se pudo generar el Sudoku."
            fail "Generator returned Nothing"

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
                    emptyCells <= targetEmptyCells

            putStrLn ""
            putStrLn "RESULTADOS:"
            putStrLn "------------------------------------------"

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
                "La cantidad de casillas vacias es correcta"
                correctRemoval

            putStrLn ""
            putStrLn $ "Casillas vacias solicitadas: "
                ++ show targetEmptyCells

            putStrLn $ "Casillas vacias obtenidas: "
                ++ show emptyCells

            putStrLn ""
            putStrLn "COMPROBANDO UNICIDAD..."
            putStrLn "------------------------------------------"

            let solutions =
                    countSolutions puzzle

            putStrLn $
                "Soluciones encontradas: " ++ show solutions

            printResult
                "El Sudoku tiene solucion unica"
                (solutions == 1)

            let allPassed =
                    validSolution
                    && validPuzzle
                    && cluesPreserved
                    && correctRemoval
                    && solutions == 1

            putStrLn ""
            putStrLn "=========================================="

            if allPassed
                then do
                    putStrLn " RESULTADO: TODAS LAS PRUEBAS SUPERADAS"
                    putStrLn "=========================================="
                else do
                    putStrLn " RESULTADO: EXISTEN PRUEBAS FALLIDAS"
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
