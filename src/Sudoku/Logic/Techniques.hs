module Sudoku.Logic.Techniques where

import Data.List (find)

import Sudoku.Types
import Sudoku.Board (applyMove)
import Sudoku.Candidates
    ( findEmptyCells
    , getCellCandidates
    , getCandidates
    )


findNakedSingle :: Board -> Maybe Move
findNakedSingle board =
    case find hasOneCandidate cellCandidates of
        Nothing -> Nothing
        Just ((row, col), [number]) ->
            Just (Move row col number)
        Just _ -> Nothing
    where
        cellCandidates =
            getCellCandidates board (findEmptyCells board)

        hasOneCandidate (_, candidates) =
            length candidates == 1

applyNakedSingle :: Board -> Maybe Board
applyNakedSingle board =
    case findNakedSingle board of
        Nothing -> Nothing
        Just move -> applyMove board move

findHiddenSingleInRegion :: Board -> [Position] -> Maybe Move
findHiddenSingleInRegion board positions =
    findSingleNumber [1 .. boardSize]
    where
        findSingleNumber [] = Nothing

        findSingleNumber (number : numbers) =
            case filter (canPlace number) positions of
                [(row, col)] -> Just (Move row col number)
                _ -> findSingleNumber numbers

        canPlace number (row, col) =
            number `elem` getCandidates board row col

findHiddenSingle :: Board -> Maybe Move
findHiddenSingle board =
    firstJust (map (findHiddenSingleInRegion board) regions)
    where
        rowRegions =
            [ [(row, col) | col <- [0 .. boardSize - 1]]
            | row <- [0 .. boardSize - 1]
            ]

        columnRegions =
            [ [(row, col) | row <- [0 .. boardSize - 1]]
            | col <- [0 .. boardSize - 1]
            ]

        blockRegions =
            [ [ (row, col)
              | row <- [blockRow * 3 .. blockRow * 3 + 2]
              , col <- [blockCol * 3 .. blockCol * 3 + 2]
              ]
            | blockRow <- [0 .. 2]
            , blockCol <- [0 .. 2]
            ]

        regions = rowRegions ++ columnRegions ++ blockRegions

firstJust :: [Maybe a] -> Maybe a
firstJust [] = Nothing
firstJust (Nothing : results) = firstJust results
firstJust (Just result : _) = Just result

applyHiddenSingle :: Board -> Maybe Board
applyHiddenSingle board =
    case findHiddenSingle board of
        Nothing -> Nothing
        Just move -> applyMove board move