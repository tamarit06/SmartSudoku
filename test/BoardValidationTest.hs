
module Main where

import Sudoku.Board (emptyBoard, isValidBoard)
import Sudoku.Types (Board, Cell)

main :: IO ()
main = do
    putStrLn "\n=== TESTS DE VALIDACION DEL TABLERO ===\n"

    runTest "Tablero vacio" $
        isValidBoard emptyBoard

    runTest "Sudoku completo y correcto" $
        isValidBoard validCompleteBoard

    runTest "Sudoku incompleto y correcto" $
        isValidBoard incompleteBoard

    runTest "Detecta duplicados en una fila" $
        not (isValidBoard duplicateRowBoard)

    runTest "Detecta duplicados en una columna" $
        not (isValidBoard duplicateColumnBoard)

    runTest "Detecta duplicados en un bloque 3x3" $
        not (isValidBoard duplicateBlockBoard)

    runTest "Rechaza numeros menores que 1" $
        not (isValidBoard invalidLowNumberBoard)

    runTest "Rechaza numeros mayores que 9" $
        not (isValidBoard invalidHighNumberBoard)

    runTest "Rechaza tableros con menos de 9 filas" $
        not (isValidBoard boardWithFewRows)

    runTest "Rechaza filas con menos de 9 celdas" $
        not (isValidBoard boardWithShortRow)

    putStrLn "\n=== FIN DE LOS TESTS ===\n"


-- Ejecuta una prueba e informa si paso o fallo.
runTest :: String -> Bool -> IO ()
runTest description result =
    putStrLn $
        (if result then "[OK] " else "[ERROR] ")
        ++ description


-- Sustituye una celda sin modificar el tablero original.
replaceCell :: Board -> Int -> Int -> Cell -> Board
replaceCell board row col newValue =
    replaceAt row newRow board
  where
    oldRow = board !! row
    newRow = replaceAt col newValue oldRow


replaceAt :: Int -> a -> [a] -> [a]
replaceAt index newValue values =
    take index values
    ++ [newValue]
    ++ drop (index + 1) values


-- Sudoku completo valido.
validCompleteBoard :: Board
validCompleteBoard =
    map (map Just)
        [ [1,2,3,4,5,6,7,8,9]
        , [4,5,6,7,8,9,1,2,3]
        , [7,8,9,1,2,3,4,5,6]
        , [2,3,4,5,6,7,8,9,1]
        , [5,6,7,8,9,1,2,3,4]
        , [8,9,1,2,3,4,5,6,7]
        , [3,4,5,6,7,8,9,1,2]
        , [6,7,8,9,1,2,3,4,5]
        , [9,1,2,3,4,5,6,7,8]
        ]


-- Sudoku incompleto, pero sin conflictos.
incompleteBoard :: Board
incompleteBoard =
    replaceCell
        (replaceCell validCompleteBoard 0 0 Nothing)
        4 4 Nothing


-- Dos numeros iguales en una misma fila, pero en bloques distintos.
duplicateRowBoard :: Board
duplicateRowBoard =
    replaceCell validCompleteBoard 0 4 (Just 1)


-- Dos numeros iguales en una misma columna, pero en bloques distintos.
duplicateColumnBoard :: Board
duplicateColumnBoard =
    replaceCell validCompleteBoard 3 0 (Just 1)


-- Dos numeros iguales dentro del mismo bloque 3x3.
duplicateBlockBoard :: Board
duplicateBlockBoard =
    replaceCell
        (replaceCell emptyBoard 0 0 (Just 1))
        1 1 (Just 1)


invalidLowNumberBoard :: Board
invalidLowNumberBoard =
    replaceCell emptyBoard 0 0 (Just 0)


invalidHighNumberBoard :: Board
invalidHighNumberBoard =
    replaceCell emptyBoard 0 0 (Just 10)


boardWithFewRows :: Board
boardWithFewRows =
    take 8 validCompleteBoard


boardWithShortRow :: Board
boardWithShortRow =
    replaceAt 0 (take 8 (head validCompleteBoard)) validCompleteBoard
