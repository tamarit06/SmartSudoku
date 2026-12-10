module Sudoku.Board where

import Sudoku.Types

-- Crea un tablero de Sudoku vacio.
emptyBoard :: Board
emptyBoard = replicate boardSize (replicate boardSize Nothing)

-- Obtiene un elemento de una lista si el indice es valido.
safeIndex :: [a] -> Int -> Maybe a
safeIndex xs index
    | index < 0 = Nothing
    | otherwise =
        case drop index xs of
            []    -> Nothing
            (x:_) -> Just x

-- Obtiene una casilla si sus coordenadas son validas.
getCell :: Board -> Int -> Int -> Maybe Cell
getCell board row col
    | not (isValidIndex row) = Nothing
    | not (isValidIndex col) = Nothing
    | otherwise = do
        selectedRow <- safeIndex board row
        safeIndex selectedRow col

-- Comprueba si un indice pertenece al rango 0..8.
isValidIndex :: Int -> Bool
isValidIndex index =
    index >= 0 && index < boardSize

-- Obtiene una fila del tablero.
getRow :: Board -> Int -> Maybe [Cell]
getRow board row
    | not (isValidIndex row) = Nothing
    | otherwise = safeIndex board row

-- Obtiene una columna del tablero.
getColumn :: Board -> Int -> Maybe [Cell]
getColumn board col
    | not (isValidIndex col) = Nothing
    | null board             = Nothing
    | otherwise =
        mapM (\row -> safeIndex row col) board

-- Obtiene el indice del bloque al que pertenece una casilla.
getBlockIndex :: Int -> Int -> Maybe Int
getBlockIndex row col
    | not (isValidIndex row) = Nothing
    | not (isValidIndex col) = Nothing
    | otherwise =
        Just ((row `div` 3) * 3 + (col `div` 3))

-- -- Obtiene las 9 celdas de un bloque 3x3 a partir de su indice.
getBlock :: Board -> Int -> Maybe [Cell]
getBlock board blockIndex
    | not (isValidIndex blockIndex) = Nothing
    | otherwise = do
        rows <- sequence
            [ safeIndex board row
            | row <- [startRow .. startRow + 2]
            ]

        blockRows <- mapM
            (\row -> sequence
                [ safeIndex row col
                | col <- [startColumn .. startColumn + 2]
                ]
            )
            rows

        return (concat blockRows)
    where
        startRow = (blockIndex `div` 3) * 3
        startColumn = (blockIndex `mod` 3) * 3

-- Obtiene el bloque al que pertenece una casilla.
getBlockAt :: Board -> Int -> Int -> Maybe [Cell]
getBlockAt board row col = do
    blockIndex <- getBlockIndex row col
    getBlock board blockIndex


-- Comprueba si una celda contiene Nothing o un numero del 1 al 9.
isValidCell :: Cell -> Bool
isValidCell Nothing = True
isValidCell (Just number) =
    number >= 1 && number <= 9


-- Comprueba que una lista de celdas no tenga numeros repetidos.
hasNoDuplicates :: [Cell] -> Bool
hasNoDuplicates [] = True

hasNoDuplicates (Nothing : rest) =
    hasNoDuplicates rest

hasNoDuplicates (Just number : rest)
    | Just number `elem` rest = False
    | otherwise = hasNoDuplicates rest

-- Comprueba que una region tenga 9 celdas validas
-- y que no contenga numeros repetidos.
isValidRegion :: [Cell] -> Bool
isValidRegion cells =
    length cells == boardSize
    && all isValidCell cells
    && hasNoDuplicates cells

-- Comprueba si una fila es valida.
isValidRow :: Board -> Int -> Bool
isValidRow board rowIndex =
    case getRow board rowIndex of
        Nothing -> False
        Just row -> isValidRegion row

-- Comprueba si una columna es valida.
isValidColumn :: Board -> Int -> Bool
isValidColumn board colIndex =
    case getColumn board colIndex of
        Nothing -> False
        Just column -> isValidRegion column

-- Comprueba si un bloque 3x3 es valido.
isValidBlock :: Board -> Int -> Bool
isValidBlock board blockIndex =
    case getBlock board blockIndex of
        Nothing -> False
        Just block -> isValidRegion block


-- Comprueba si un tablero cumple todas las reglas del Sudoku.
isValidBoard :: Board -> Bool
isValidBoard board =
    hasValidDimensions
    && all (isValidRow board) [0 .. boardSize - 1]
    && all (isValidColumn board) [0 .. boardSize - 1]
    && all (isValidBlock board) [0 .. boardSize - 1]
    where
        hasValidDimensions =
            length board == boardSize
            && all ((== boardSize) . length) board


-- Sustituye un elemento de una lista si el indice es valido.
replaceAt :: [a] -> Int -> a -> Maybe [a]
replaceAt xs index newValue
    | index < 0 = Nothing
    | otherwise =
        case xs of
            [] -> Nothing
            (x:rest)
                | index == 0 ->
                    Just (newValue : rest)
                | otherwise -> do
                    newRest <- replaceAt rest (index - 1) newValue
                    return (x : newRest)

-- Construye un tablero nuevo sustituyendo una casilla.
setCell :: Board -> Int -> Int -> Cell -> Maybe Board
setCell board row col newCell
    | not (isValidIndex row) = Nothing
    | not (isValidIndex col) = Nothing
    | otherwise = do
        selectedRow <- safeIndex board row

        newRow <- replaceAt selectedRow col newCell

        replaceAt board row newRow

-- Coloca un numero en una casilla vacia.
applyMove :: Board -> Move -> Maybe Board
applyMove board move
    | not (isValidCell (Just number)) = Nothing
    | not (isValidIndex row) = Nothing
    | not (isValidIndex col) = Nothing
    | getCell board row col /= Just Nothing = Nothing
    | otherwise =
        setCell board row col (Just number)
    where
        row = moveRow move
        col = moveColumn move
        number = moveNumber move

-- Comprueba si un movimiento respeta las reglas del Sudoku.
isValidMove :: Board -> Move -> Bool
isValidMove board move =
    case applyMove board move of
        Nothing -> False

        Just newBoard ->
            isValidRow newBoard row
            && isValidColumn newBoard col
            && isValidBlock newBoard blockIndex
    where
        row = moveRow move
        col = moveColumn move

        blockIndex =
            case getBlockIndex row col of
                Just index -> index
                Nothing -> -1
isCompleteBoard :: Board -> Bool
isCompleteBoard board =
    all (all (/= Nothing)) board

isSolvedBoard :: Board -> Bool
isSolvedBoard board =
    isCompleteBoard board && isValidBoard board