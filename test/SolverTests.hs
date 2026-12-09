module SolverTests
    ( solverSuites
    ) where

import Data.List (nub)

import Harness
import Fixtures
import Sudoku.Types
import Sudoku.Board (emptyBoard, isValidBoard)
import Sudoku.Candidates (findEmptyCells)
import Sudoku.Regions (allPositions)
import Sudoku.Solver
import Sudoku.Generator


solverSuites :: [Suite]
solverSuites =
    [ solverSuite
    , uniquenessSuite
    , generatorSuite
    ]


solverSuite :: Suite
solverSuite =
    ( "Solver"
    ,
        [ checkEq
            "resuelve el puzzle de referencia"
            (Just referenceSolution)
            (solve referencePuzzle)

        , checkEq
            "un tablero completo se devuelve igual"
            (Just referenceSolution)
            (solve referenceSolution)

        , checkEq
            "tablero invalido: sin solucion"
            Nothing
            (solve duplicateBoard)

        , checkEq
            "tablero valido pero sin solucion"
            Nothing
            (solve unsolvableBoard)

        , check
            "la solucion respeta las pistas"
            (givensPreserved referencePuzzle (solve referencePuzzle))

        , check
            "determinista: misma solucion y misma traza"
            (solveWithTrace referencePuzzle == solveWithTrace referencePuzzle)

        , check
            "solve coincide con el resultado de solveWithTrace"
            (solve referencePuzzle == fst (solveWithTrace referencePuzzle))

        , check
            "la traza empieza eligiendo una casilla"
            (startsWithSelection (snd (solveWithTrace referencePuzzle)))

        , checkEq
            "tablero invalido: traza vacia"
            (Nothing, [])
            (solveWithTrace duplicateBoard)

        , check
            "solve del tablero vacio: tablero completo y valido"
            (isCompleteValid (solve emptyBoard))

        , check
            "solve del tablero vacio es determinista"
            (solve emptyBoard == solve emptyBoard)
        ]
    )
    where
        startsWithSelection (CellSelected _ _ : _) = True
        startsWithSelection _ = False


uniquenessSuite :: Suite
uniquenessSuite =
    ( "Unicidad (countSolutions)"
    ,
        [ checkEq
            "puzzle de referencia: 1 solucion"
            1
            (countSolutions referencePuzzle)

        , checkEq
            "tablero completo: 1 solucion"
            1
            (countSolutions referenceSolution)

        , checkEq
            "tablero con rectangulo mortal: 2 soluciones"
            2
            (countSolutions multiSolutionBoard)

        , checkEq
            "tablero invalido: 0 soluciones"
            0
            (countSolutions duplicateBoard)

        , checkEq
            "tablero sin solucion: 0 soluciones"
            0
            (countSolutions unsolvableBoard)
        ]
    )


generatorSuite :: Suite
generatorSuite =
    ( "Generator"
    ,
        [ checkIO "generateCompleteSudoku: tablero completo y valido" $ do
            result <- generateCompleteSudoku
            pure (isCompleteValid result)

        , checkIO "generateCompleteSudoku: produce tableros distintos" $ do
            boards <- mapM (const generateCompleteSudoku) [1 .. 3 :: Int]
            pure (length (nub boards) > 1)

        , checkIO "generateSudoku 30: 30 vacias, unico y con pistas conservadas" $ do
            result <- generateSudoku 30
            pure (case result of
                Nothing -> False
                Just puzzle ->
                    countEmpty puzzle == 30
                        && countSolutions puzzle == 1
                        && givensPreserved puzzle (solve puzzle))

        , checkIO "generateSudoku 0: tablero completo" $ do
            result <- generateSudoku 0
            pure (fmap countEmpty result == Just 0)

        , checkEqIO
            "generateSudoku con objetivo negativo: Nothing"
            Nothing
            (generateSudoku (-1))

        , checkEqIO
            "generateSudoku con objetivo 82: Nothing"
            Nothing
            (generateSudoku 82)

        , check
            "removeCells con objetivo 0 no cambia el tablero"
            (removeCells referenceSolution allPositions 0 == referenceSolution)

        , check
            "removeCells sin posiciones no cambia el tablero"
            (removeCells referencePuzzle [] 60 == referencePuzzle)

        , check
            "removeCells alcanza el objetivo conservando la unicidad"
            (let board = removeCells referenceSolution allPositions 40
             in countEmpty board == 40 && countSolutions board == 1)
        ]
    )


-- Un tablero resuelto: sin casillas vacias y valido.
isCompleteValid :: Maybe Board -> Bool
isCompleteValid Nothing = False
isCompleteValid (Just board) =
    null (findEmptyCells board) && isValidBoard board