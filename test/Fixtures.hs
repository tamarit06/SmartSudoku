module Fixtures
    ( parseBoard
    , referencePuzzle
    , referenceSolution
    , lockedPuzzle
    , lockedSolution
    , pairPuzzle
    , pairSolution
    , multiSolutionBoard
    , unsolvableBoard
    , duplicateBoard
    , countEmpty
    , givensPreserved
      , expertPuzzle
    , expertSolution
    ) where

import Data.Char (isSpace)

import Sudoku.Types


-- Convierte texto en un tablero: '.' o '0' son casillas vacias.
-- Los espacios y saltos de linea se ignoran.
parseBoard :: String -> Board
parseBoard text =
    chunk (map toCell (filter (not . isSpace) text))
    where
        toCell '.' = Nothing
        toCell '0' = Nothing
        toCell digit = Just (fromEnum digit - fromEnum '0')

        chunk [] = []
        chunk cells = take boardSize cells : chunk (drop boardSize cells)


fromRows :: [String] -> Board
fromRows = parseBoard . unlines


-- Puzzle clasico de Wikipedia: 30 pistas, solucion unica,
-- se resuelve solo con singles.
referencePuzzle :: Board
referencePuzzle = fromRows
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

referenceSolution :: Board
referenceSolution = fromRows
    [ "534678912"
    , "672195348"
    , "198342567"
    , "859761423"
    , "426853791"
    , "713924856"
    , "961537284"
    , "287419635"
    , "345286179"
    ]


-- Puzzle que exige Locked Candidates (los singles no bastan).
lockedPuzzle :: Board
lockedPuzzle = fromRows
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

lockedSolution :: Board
lockedSolution = fromRows
    [ "451679283"
    , "682413579"
    , "937825146"
    , "143596827"
    , "268347915"
    , "795281634"
    , "324958761"
    , "576132498"
    , "819764352"
    ]


-- Puzzle que exige Naked Pair (ni los singles ni Locked Candidates bastan).
pairPuzzle :: Board
pairPuzzle = fromRows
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

pairSolution :: Board
pairSolution = fromRows
    [ "628395174"
    , "435718296"
    , "719462853"
    , "941876532"
    , "286953417"
    , "357124689"
    , "894231765"
    , "163547928"
    , "572689341"
    ]


-- La solucion de referencia con un "rectangulo mortal" vacio:
-- tiene exactamente dos soluciones.
multiSolutionBoard :: Board
multiSolutionBoard =
    [ [ if (row, col) `elem` blanks then Nothing else cell
      | (col, cell) <- zip [0 ..] cells
      ]
    | (row, cells) <- zip [0 ..] referenceSolution
    ]
    where
        blanks :: [Position]
        blanks = [(0, 3), (0, 4), (3, 3), (3, 4)]


-- Tablero valido (sin duplicados) pero sin solucion:
-- la casilla (0,8) no tiene ningun candidato.
unsolvableBoard :: Board
unsolvableBoard = fromRows
    ( ["12345678.", "........9"]
        ++ replicate 7 "........."
    )


-- Tablero invalido: dos 5 en la misma fila.
duplicateBoard :: Board
duplicateBoard = fromRows
    ( ["55......."]
        ++ replicate 8 "........."
    )


-- Cuenta las casillas vacias de un tablero.
countEmpty :: Board -> Int
countEmpty board =
    length (filter (== Nothing) (concat board))


-- Comprueba que una solucion respeta todas las pistas del puzzle.
givensPreserved :: Board -> Maybe Board -> Bool
givensPreserved _ Nothing = False
givensPreserved puzzle (Just solution) =
    and
        [ given == solved
        | (given, solved) <- zip (concat puzzle) (concat solution)
        , given /= Nothing
        ]
-- Puzzle que las cuatro tecnicas no consiguen resolver (Experto).
expertPuzzle :: Board
expertPuzzle = fromRows
    [ ".3..9...."
    , "..5..364."
    , ".2....3.1"
    , "...2....5"
    , ".64...92."
    , "...1.4..."
    , "..9...5.."
    , "........3"
    , "6.8..5..."
    ]

expertSolution :: Board
expertSolution = fromRows
    [ "436591287"
    , "815723649"
    , "927648351"
    , "783269415"
    , "164357928"
    , "592184736"
    , "379812564"
    , "251476893"
    , "648935172"
    ]