module Sudoku.Logic.Techniques where

import Data.List (find)

import Sudoku.Types
import Sudoku.Board (applyMove)
import Sudoku.Logic.CandidateState



-- Obtiene las posiciones de una fila.
getRowPositions :: Int -> [Position]
getRowPositions row =
    [(row, col) | col <- [0 .. boardSize - 1]]


-- Obtiene las posiciones de una columna.
getColumnPositions :: Int -> [Position]
getColumnPositions col =
    [(row, col) | row <- [0 .. boardSize - 1]]


-- Obtiene las posiciones de un bloque.
getBlockPositions :: Int -> [Position]
getBlockPositions blockIndex =
    [ (row, col)
    | row <- [startRow .. startRow + 2]
    , col <- [startCol .. startCol + 2]
    ]
    where
        startRow = (blockIndex `div` 3) * 3
        startCol = (blockIndex `mod` 3) * 3


-- Obtiene el indice del bloque de una posicion.
getPositionBlockIndex :: Position -> Int
getPositionBlockIndex (row, col) =
    (row `div` 3) * 3 + (col `div` 3)


-- Comprueba si una posicion contiene un candidato.
hasCandidate :: CandidateState -> Position -> Int -> Bool
hasCandidate state position number =
    case getCandidatesFromState position state of
        Nothing -> False
        Just candidates -> number `elem` candidates


-- Busca una celda que tenga exactamente un candidato.
findNakedSingle :: CandidateState -> Maybe Move
findNakedSingle state =
    case find hasOneCandidate state of
        Nothing -> Nothing
        Just ((row, col), [number]) ->
            Just (Move row col number)
        Just _ -> Nothing
    where
        hasOneCandidate (_, candidates) =
            length candidates == 1


-- Aplica el Naked Single y actualiza el tablero y los candidatos.
applyNakedSingle :: Board -> CandidateState -> Maybe (Board, CandidateState)
applyNakedSingle board state =
    case findNakedSingle state of
        Nothing -> Nothing
        Just move -> applyMoveAndUpdateState board state move


-- Busca un Hidden Single dentro de una region.
findHiddenSingleInRegion :: CandidateState -> [Position] -> Maybe Move
findHiddenSingleInRegion state positions =
    findSingleNumber [1 .. boardSize]
    where
        findSingleNumber [] = Nothing

        findSingleNumber (number : numbers) =
            case filter (\position -> hasCandidate state position number) positions of
                [(row, col)] -> Just (Move row col number)
                _ -> findSingleNumber numbers


-- Busca un Hidden Single en filas, columnas y bloques.
findHiddenSingle :: CandidateState -> Maybe Move
findHiddenSingle state =
    firstJust (map (findHiddenSingleInRegion state) regions)
    where
        rowRegions =
            map getRowPositions [0 .. boardSize - 1]

        columnRegions =
            map getColumnPositions [0 .. boardSize - 1]

        blockRegions =
            map getBlockPositions [0 .. boardSize - 1]

        regions = rowRegions ++ columnRegions ++ blockRegions


-- Devuelve el primer resultado encontrado que no sea Nothing.
firstJust :: [Maybe a] -> Maybe a
firstJust [] = Nothing
firstJust (Nothing : results) = firstJust results
firstJust (Just result : _) = Just result


-- Aplica un movimiento y actualiza el estado de candidatos.
applyMoveAndUpdateState :: Board -> CandidateState -> Move -> Maybe (Board, CandidateState)
applyMoveAndUpdateState board state move = do
    newBoard <- applyMove board move
    let newState = updateCandidateStateAfterMove move state
    Just (newBoard, newState)


-- Aplica el Hidden Single y actualiza ambas estructuras.
applyHiddenSingle :: Board -> CandidateState -> Maybe (Board, CandidateState)
applyHiddenSingle board state =
    case findHiddenSingle state of
        Nothing -> Nothing
        Just move -> applyMoveAndUpdateState board state move


-- Posiciones de la region objetivo donde se puede eliminar el numero:
-- las que no son del patron original y todavia lo tienen como candidato.
getLockedCandidateEliminations
    :: CandidateState
    -> Int
    -> [Position]
    -> [Position]
    -> [Position]
getLockedCandidateEliminations state number sourcePositions targetPositions =
    [ position
    | position <- targetPositions
    , position `notElem` sourcePositions
    , hasCandidate state position number
    ]


-- Busca todos los patrones Pointing del tablero.
findPointingCandidates :: CandidateState -> [LockedCandidate]
findPointingCandidates state =
    concatMap findPointingInBlock [0 .. boardSize - 1]
    where
        findPointingInBlock blockIndex =
            concatMap (findPointingForNumber blockIndex) [1 .. boardSize]

        findPointingForNumber blockIndex number =
            case filter
                (\position -> hasCandidate state position number)
                (getBlockPositions blockIndex) of

                positions@((row, col) : _)
                    | length positions < 2 || length positions > 3 ->
                        []

                    | all ((== row) . fst) positions ->
                        createPointing
                            number
                            blockIndex
                            positions
                            (RowRegion row)
                            (getRowPositions row)

                    | all ((== col) . snd) positions ->
                        createPointing
                            number
                            blockIndex
                            positions
                            (ColumnRegion col)
                            (getColumnPositions col)

                _ -> []

        createPointing number blockIndex sourcePositions targetRegion targetPositions
            | null eliminations = []
            | otherwise =
                [ LockedCandidate
                    { lockedType = Pointing
                    , lockedNumber = number
                    , lockedSourceRegion = BlockRegion blockIndex
                    , lockedTargetRegion = targetRegion
                    , lockedSourcePositions = sourcePositions
                    , lockedEliminationPositions = eliminations
                    }
                ]
            where
                eliminations =
                    getLockedCandidateEliminations
                        state
                        number
                        sourcePositions
                        targetPositions


-- Busca todos los patrones Claiming del tablero.
findClaimingCandidates :: CandidateState -> [LockedCandidate]
findClaimingCandidates state =
    concatMap findClaimingInRegion regions
    where
        rowRegions =
            [ (RowRegion row, getRowPositions row)
            | row <- [0 .. boardSize - 1]
            ]

        columnRegions =
            [ (ColumnRegion col, getColumnPositions col)
            | col <- [0 .. boardSize - 1]
            ]

        regions = rowRegions ++ columnRegions

        findClaimingInRegion (sourceRegion, regionPositions) =
            concatMap
                (findClaimingForNumber sourceRegion regionPositions)
                [1 .. boardSize]

        findClaimingForNumber sourceRegion regionPositions number =
            case filter
                (\position -> hasCandidate state position number)
                regionPositions of

                positions@(firstPosition : _)
                    | length positions >= 2
                        && length positions <= 3
                        && sameBlock firstPosition positions ->
                            createClaiming
                                sourceRegion
                                number
                                firstPosition
                                positions

                _ -> []

        sameBlock firstPosition =
            all ((== getPositionBlockIndex firstPosition) . getPositionBlockIndex)

        createClaiming sourceRegion number firstPosition positions
            | null eliminations = []
            | otherwise =
                [ LockedCandidate
                    { lockedType = Claiming
                    , lockedNumber = number
                    , lockedSourceRegion = sourceRegion
                    , lockedTargetRegion = BlockRegion blockIndex
                    , lockedSourcePositions = positions
                    , lockedEliminationPositions = eliminations
                    }
                ]
            where
                blockIndex = getPositionBlockIndex firstPosition

                eliminations =
                    getLockedCandidateEliminations
                        state
                        number
                        positions
                        (getBlockPositions blockIndex)

-- Busca todos los patrones Locked Candidates del tablero.
findLockedCandidates :: CandidateState -> [LockedCandidate]
findLockedCandidates state =
    findPointingCandidates state
        ++ findClaimingCandidates state
    
-- Aplica todas las eliminaciones de los patrones encontrados.
applyLockedCandidates :: CandidateState -> [LockedCandidate] -> CandidateState
applyLockedCandidates state lockedCandidates =
    foldl applyEliminations state lockedCandidates
    where
        applyEliminations currentState lockedCandidate =
            foldl
                (\current position ->
                    removeCandidate
                        position
                        (lockedNumber lockedCandidate)
                        current
                )
                currentState
                (lockedEliminationPositions lockedCandidate)