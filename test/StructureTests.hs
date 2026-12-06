module StructureTests
    ( structureSuites
    ) where

import Data.List (nub, sort)

import Harness
import Fixtures
import Sudoku.Types
import Sudoku.Regions
import Sudoku.Random (shuffleList)
import Sudoku.Board (emptyBoard, isValidMove)
import Sudoku.Candidates
import Sudoku.Generator (generateSudoku)


structureSuites :: [Suite]
structureSuites =
    [ regionsSuite
    , randomSuite
    , candidatesSuite
    ]


regionsSuite :: Suite
regionsSuite =
    ( "Regions"
    ,
        [ checkEq "hay 81 posiciones" 81 (length allPositions)

        , checkEq "hay 27 regiones" 27 (length allRegions)

        , check
            "cada region tiene 9 posiciones distintas"
            (all hasNineDistinct allRegions)

        , check
            "cada casilla pertenece a exactamente 3 regiones"
            (all inThreeRegions allPositions)

        , check
            "cada casilla tiene 20 peers"
            (all ((== 20) . length . getPeers) allPositions)

        , check
            "getPeers no incluye a la propia casilla"
            (all (\position -> position `notElem` getPeers position) allPositions)

        , check
            "arePeers es simetrica"
            (and
                [ arePeers first second == arePeers second first
                | first <- allPositions
                , second <- allPositions
                ])

        , checkEq "bloque de (0,0)" 0 (getPositionBlockIndex (0, 0))
        , checkEq "bloque de (0,8)" 2 (getPositionBlockIndex (0, 8))
        , checkEq "bloque de (4,4)" 4 (getPositionBlockIndex (4, 4))
        , checkEq "bloque de (8,8)" 8 (getPositionBlockIndex (8, 8))

        , checkEq
            "posiciones del bloque 4"
            [(3,3), (3,4), (3,5), (4,3), (4,4), (4,5), (5,3), (5,4), (5,5)]
            (regionPositions (BlockRegion 4))

        , checkEq
            "allRegionPositions coincide con allRegions"
            (map regionPositions allRegions)
            allRegionPositions

        , check
            "orden de las regiones: filas, columnas, bloques"
            (head allRegions == RowRegion 0
                && allRegions !! 9 == ColumnRegion 0
                && allRegions !! 18 == BlockRegion 0)
        ]
    )
    where
        hasNineDistinct region =
            let positions = regionPositions region
            in length positions == 9 && length (nub positions) == 9

        inThreeRegions position =
            length (filter (position `elem`) (map regionPositions allRegions)) == 3


randomSuite :: Suite
randomSuite =
    ( "Random"
    ,
        [ checkIO "shuffleList conserva los elementos" $ do
            shuffled <- shuffleList [1 .. 9 :: Int]
            pure (sort shuffled == [1 .. 9])

        , checkEqIO "shuffleList de una lista vacia" [] (shuffleList ([] :: [Int]))

        , checkEqIO "shuffleList de un elemento" [7] (shuffleList [7 :: Int])

        , checkIO "shuffleList cambia el orden (en alguna de 5 ejecuciones)" $ do
            results <- mapM (const (shuffleList [1 .. 20 :: Int])) [1 .. 5 :: Int]
            pure (any (/= [1 .. 20]) results)
        ]
    )


candidatesSuite :: Suite
candidatesSuite =
    ( "Candidates"
    ,
        [ checkEq
            "tablero vacio: los 9 candidatos"
            [1 .. 9]
            (getCandidates emptyBoard 4 4)

        , checkEq
            "casilla (0,2) del puzzle de referencia"
            [1, 2, 4]
            (getCandidates referencePuzzle 0 2)

        , checkEq
            "casilla (4,4) del puzzle de referencia"
            [5]
            (getCandidates referencePuzzle 4 4)

        , checkEq
            "casilla ocupada: lista vacia"
            []
            (getCandidates referencePuzzle 0 0)

        , checkEq
            "fila fuera de rango: lista vacia"
            []
            (getCandidates referencePuzzle 9 0)

        , checkEq
            "columna negativa: lista vacia"
            []
            (getCandidates referencePuzzle 0 (-1))

        , checkEq
            "puzzle de referencia: 51 casillas vacias"
            51
            (length (findEmptyCells referencePuzzle))

        , checkEq
            "tablero vacio: 81 casillas vacias"
            81
            (length (findEmptyCells emptyBoard))

        , checkEq
            "getCellCandidates asocia cada casilla con sus candidatos"
            [((0, 2), [1, 2, 4]), ((4, 4), [5])]
            (getCellCandidates referencePuzzle [(0, 2), (4, 4)])

        , check
            "equivale a la version antigua (puzzle de referencia)"
            (matchesReference referencePuzzle)

        , check
            "equivale a la version antigua (tablero con dos soluciones)"
            (matchesReference multiSolutionBoard)

        , checkIO "equivale a la version antigua (tableros generados)" $ do
            boards <- mapM generateSudoku [20, 35, 45]
            pure (all (maybe False matchesReference) boards)

        , checkEq
            "selectCell de una lista vacia"
            Nothing
            (selectCell [])

        , checkEq
            "selectCell elige la casilla con menos candidatos"
            (Just ((1, 1), [4]))
            (selectCell [((0, 0), [1, 2]), ((1, 1), [4]), ((2, 2), [1, 2, 3])])

        , checkEq
            "selectCell conserva la primera en caso de empate"
            (Just ((0, 0), [1, 2]))
            (selectCell [((0, 0), [1, 2]), ((1, 1), [3, 4])])
        ]
    )


-- Compara getCandidates con la definicion antigua (basada en isValidMove)
-- en todas las casillas. Solo es equivalente en tableros validos.
matchesReference :: Board -> Bool
matchesReference board =
    and
        [ reference row col == getCandidates board row col
        | (row, col) <- allPositions
        ]
    where
        reference row col =
            filter
                (\number -> isValidMove board (Move row col number))
                [1 .. boardSize]