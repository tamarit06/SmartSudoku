
module Sudoku.Generator.Intelligent.Moves
    ( generateMoves
    , applyClueChange
    ) where

import Data.List (nub, foldl')

import Sudoku.Types
import Sudoku.Board (getCell, setCell)
import Sudoku.Regions (getPeers)

import Sudoku.Generator.Intelligent.Types


-- ============================================================
-- GENERACION DE MOVIMIENTOS
-- ============================================================

generateMoves
    :: GenerationObjective
    -> Board
    -> Candidate
    -> OpportunityAnalysis
    -> [ClueChange]

generateMoves objective solution candidate analysis =
    if null directedMoves
        then exploratoryMoves
        else directedMoves
    where
        board = candidateBoard candidate
        history = candidateHistory candidate

        directedMoves =
            case objective of
                IncreaseDifficulty ->
                    movesFromCreationPotentials
                        board
                        (structuralPotentials analysis)

                DecreaseDifficulty ->
                    movesFromDestructionPotentials
                        solution
                        board
                        history
                        (structuralPotentials analysis)

        exploratoryMoves =
            case objective of
                IncreaseDifficulty ->
                    generateExploratoryRemovals board

                DecreaseDifficulty ->
                    generateExploratoryRestorations
                        solution
                        board
                        history


-- ============================================================
-- MOVIMIENTOS ESTRUCTURALES
-- ============================================================

movesFromCreationPotentials
    :: Board
    -> [StructuralPotential]
    -> [ClueChange]

movesFromCreationPotentials board potentials =
    nub
        [ move
        | potential <- potentials
        , condition <- potentialMissingConditions potential
        , move <- case condition of
            CandidateMustBePresent position number ->
                generateRemovalMoves board position number

            CandidateMustBeAbsent _ _ ->
                []
        ]


movesFromDestructionPotentials
    :: Board
    -> Board
    -> [ClueChange]
    -> [StructuralPotential]
    -> [ClueChange]

movesFromDestructionPotentials solution board history potentials =
    nub
        [ move
        | potential <- potentials
        , condition <- potentialMissingConditions potential
        , move <- case condition of
            CandidateMustBeAbsent position number ->
                generateRestorationMoves
                    solution board history position number

            CandidateMustBePresent _ _ ->
                []
        ]


-- ============================================================
-- CREACION DE PATRONES
-- ============================================================

generateRemovalMoves
    :: Board
    -> Position
    -> Int
    -> [ClueChange]

generateRemovalMoves board targetPosition number =
    [ ClueRemoved position number
    | position <- getPeers targetPosition
    , let (row, col) = position
    , getCell board row col == Just (Just number)
    ]


-- ============================================================
-- DESTRUCCION DE PATRONES
-- ============================================================

generateRestorationMoves
    :: Board
    -> Board
    -> [ClueChange]
    -> Position
    -> Int
    -> [ClueChange]

generateRestorationMoves solution board history targetPosition number =
    [ ClueRestored position number
    | position <- getPeers targetPosition
    , let (row, col) = position
    , isEmptyCell board position
    , isCurrentlyRemoved history position
    , getCell solution row col == Just (Just number)
    ]


-- ============================================================
-- MOVIMIENTOS EXPLORATORIOS
-- ============================================================

generateExploratoryRemovals :: Board -> [ClueChange]

generateExploratoryRemovals board =
    [ ClueRemoved (row, col) number
    | row <- [0 .. boardSize - 1]
    , col <- [0 .. boardSize - 1]
    , Just (Just number) <- [getCell board row col]
    ]


generateExploratoryRestorations
    :: Board
    -> Board
    -> [ClueChange]
    -> [ClueChange]

generateExploratoryRestorations solution board history =
    [ ClueRestored position number
    | position <- removedPositions
    , let (row, col) = position
    , isEmptyCell board position
    , Just (Just number) <- [getCell solution row col]
    ]
    where
        removedPositions =
            nub
                [ position
                | ClueRemoved position _ <- history
                , isCurrentlyRemoved history position
                ]


-- ============================================================
-- CONSULTA DEL HISTORIAL
-- ============================================================

isCurrentlyRemoved :: [ClueChange] -> Position -> Bool

isCurrentlyRemoved history position =
    foldl' updateRemovalState False history
    where
        updateRemovalState currentState change =
            case change of
                ClueRemoved changedPosition _
                    | changedPosition == position -> True

                ClueRestored changedPosition _
                    | changedPosition == position -> False

                _ -> currentState


isEmptyCell :: Board -> Position -> Bool

isEmptyCell board (row, col) =
    getCell board row col == Just Nothing


-- ============================================================
-- APLICACION DE CAMBIOS
-- ============================================================

applyClueChange :: Board -> ClueChange -> Maybe Board

applyClueChange board change =
    case change of

        ClueRemoved (row, col) number ->
            case getCell board row col of
                Just (Just currentNumber)
                    | currentNumber == number ->
                        setCell board row col Nothing

                _ -> Nothing

        ClueRestored (row, col) number
            | number >= 1 && number <= 9 ->
                case getCell board row col of
                    Just Nothing ->
                        setCell board row col (Just number)

                    _ -> Nothing

            | otherwise -> Nothing
