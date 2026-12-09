module LogicTests
    ( logicSuites
    ) where

import Control.Monad (join)
import Data.List (sort)

import Harness
import Fixtures
import Sudoku.Types
import Sudoku.Regions
import Sudoku.Board (emptyBoard, getCell)
import Sudoku.Solver (solve)
import Sudoku.Generator (generateSudoku)
import Sudoku.Logic.Types
import Sudoku.Logic.CandidateState
import Sudoku.Logic.Step
import Sudoku.Logic.Techniques
import Sudoku.Logic.Techniques.NakedSingle (findNakedSingle)
import Sudoku.Logic.Techniques.HiddenSingle (findHiddenSingle)
import Sudoku.Logic.Techniques.LockedCandidates (findLockedCandidates)
import Sudoku.Logic.Techniques.NakedPair (findNakedPair)


logicSuites :: [Suite]
logicSuites =
    [ nakedSingleSuite
    , hiddenSingleSuite
    , lockedCandidatesSuite
    , nakedPairSuite
    , stepSuite
    , facadeSuite
    , correctnessSuite
    ]


-- ---------------------------------------------------------------
-- Estados de candidatos hechos a mano
-- ---------------------------------------------------------------

-- El 7 solo cabe en (0,3) dentro de la fila 0.
hiddenState :: CandidateState
hiddenState = [((0, 0), [1, 2]), ((0, 1), [1, 2]), ((0, 3), [1, 7])]

-- Cuatro casillas con los mismos dos candidatos: ningun hidden single.
rectangleState :: CandidateState
rectangleState =
    [ ((0, 0), [1, 2]), ((0, 1), [1, 2])
    , ((1, 0), [1, 2]), ((1, 1), [1, 2])
    ]

-- El 5 del bloque 0 solo esta en la fila 0 (Pointing): se quita de (0,5).
pointingState :: CandidateState
pointingState = [((0, 1), [5, 6]), ((0, 2), [5, 7]), ((0, 5), [5, 8])]

-- El 5 de la fila 0 solo esta en el bloque 1 (Claiming): se quita de (1,3).
claimingState :: CandidateState
claimingState = [((0, 3), [5, 6]), ((0, 4), [5, 7]), ((1, 3), [5, 8])]

-- Par {3,8} en (0,0) y (0,1): se quitan de (0,2) y (0,3).
pairState :: CandidateState
pairState =
    [ ((0, 0), [3, 8]), ((0, 1), [3, 8])
    , ((0, 2), [3, 5, 8]), ((0, 3), [1, 3])
    ]

-- Tres casillas con el mismo par: no es un Naked Pair.
tripleState :: CandidateState
tripleState = [((0, 0), [3, 8]), ((0, 1), [3, 8]), ((0, 2), [3, 8])]

-- Un par sin nada que eliminar.
pairWithoutEliminationState :: CandidateState
pairWithoutEliminationState = [((0, 0), [3, 8]), ((0, 1), [3, 8])]


-- Resumen de un paso con las eliminaciones ordenadas.
summary :: LogicStep -> (Technique, Maybe Region, [(Position, Int)])
summary step =
    (stepTechnique step, stepRegion step, sortedEliminations (stepEffect step))
    where
        sortedEliminations (Elimination eliminations) = sort eliminations
        sortedEliminations (Placement _) = []


stateOf :: CandidateState -> SolverState
stateOf candidates =
    SolverState
        { stateBoard = emptyBoard
        , stateCandidates = candidates
        }


-- ---------------------------------------------------------------
-- Tecnicas
-- ---------------------------------------------------------------

nakedSingleSuite :: Suite
nakedSingleSuite =
    ( "Naked Single"
    ,
        [ checkEq
            "encuentra la casilla con un unico candidato"
            (Just LogicStep
                { stepTechnique = NakedSingle
                , stepRegion = Nothing
                , stepEffect = Placement (Move 0 1 5)
                })
            (findNakedSingle [((0, 0), [1, 2]), ((0, 1), [5])])

        , checkEq
            "ninguna casilla con un candidato: Nothing"
            Nothing
            (findNakedSingle [((0, 0), [1, 2])])

        , checkEq
            "estado vacio: Nothing"
            Nothing
            (findNakedSingle [])
        ]
    )


hiddenSingleSuite :: Suite
hiddenSingleSuite =
    ( "Hidden Single"
    ,
        [ checkEq
            "encuentra el numero que solo cabe en una casilla de la fila"
            (Just LogicStep
                { stepTechnique = HiddenSingle
                , stepRegion = Just (RowRegion 0)
                , stepEffect = Placement (Move 0 3 7)
                })
            (findHiddenSingle hiddenState)

        , checkEq
            "cuatro casillas con el mismo par: Nothing"
            Nothing
            (findHiddenSingle rectangleState)
        ]
    )


lockedCandidatesSuite :: Suite
lockedCandidatesSuite =
    ( "Locked Candidates"
    ,
        [ checkEq
            "Pointing: elimina el 5 de (0,5)"
            (Just LogicStep
                { stepTechnique = LockedCandidates
                , stepRegion = Just (BlockRegion 0)
                , stepEffect = Elimination [((0, 5), 5)]
                })
            (findLockedCandidates pointingState)

        , checkEq
            "Claiming: elimina el 5 de (1,3)"
            (Just LogicStep
                { stepTechnique = LockedCandidates
                , stepRegion = Just (RowRegion 0)
                , stepEffect = Elimination [((1, 3), 5)]
                })
            (findLockedCandidates claimingState)

        , checkEq
            "sin patrones: Nothing"
            Nothing
            (findLockedCandidates [((0, 0), [1, 2])])
        ]
    )


nakedPairSuite :: Suite
nakedPairSuite =
    ( "Naked Pair"
    ,
        [ checkEq
            "elimina el par de las demas casillas de la fila"
            (Just
                ( NakedPair
                , Just (RowRegion 0)
                , [((0, 2), 3), ((0, 2), 8), ((0, 3), 3)]
                ))
            (fmap summary (findNakedPair pairState))

        , checkEq
            "tres casillas con el mismo par: Nothing"
            Nothing
            (findNakedPair tripleState)

        , checkEq
            "par sin eliminaciones: Nothing"
            Nothing
            (findNakedPair pairWithoutEliminationState)
        ]
    )


-- ---------------------------------------------------------------
-- Step y estado
-- ---------------------------------------------------------------

initialState :: SolverState
initialState = initializeSolverState referencePuzzle


placement :: Int -> Int -> Int -> LogicStep
placement row col number =
    LogicStep
        { stepTechnique = NakedSingle
        , stepRegion = Nothing
        , stepEffect = Placement (Move row col number)
        }


elimination :: [(Position, Int)] -> LogicStep
elimination eliminations =
    LogicStep
        { stepTechnique = LockedCandidates
        , stepRegion = Nothing
        , stepEffect = Elimination eliminations
        }


stepSuite :: Suite
stepSuite =
    ( "Step y estado"
    ,
        [ check
            "initializeSolverState conserva el tablero"
            (stateBoard initialState == referencePuzzle)

        , checkEq
            "estado inicial: una entrada por casilla vacia"
            51
            (length (stateCandidates initialState))

        , check
            "colocar un numero actualiza tablero y candidatos"
            placementWorks

        , checkEq
            "colocar sobre una casilla ocupada: Nothing"
            Nothing
            (fmap stateBoard (applyStep (placement 0 0 1) initialState))

        , check
            "eliminar un candidato existente lo quita"
            eliminationWorks

        , checkEq
            "eliminar un candidato inexistente: Nothing"
            Nothing
            (fmap stateCandidates (applyStep (elimination [((0, 2), 9)]) initialState))

        , check
            "hasContradiction detecta una casilla sin candidatos"
            (hasContradiction [((0, 0), [])])

        , check
            "el estado inicial no tiene contradiccion"
            (not (hasContradiction (stateCandidates initialState)))
        ]
    )
    where
        placementWorks =
            case applyStep (placement 0 2 4) initialState of
                Nothing -> False
                Just newState ->
                    let candidates = stateCandidates newState
                    in getCell (stateBoard newState) 0 2 == Just (Just 4)
                        && lookup (0, 2) candidates == Nothing
                        && length candidates == 50
                        && all
                            (\peer -> not (hasCandidate candidates peer 4))
                            (getPeers (0, 2))

        eliminationWorks =
            case applyStep (elimination [((0, 2), 1)]) initialState of
                Nothing -> False
                Just newState ->
                    getCandidatesFromState (0, 2) (stateCandidates newState)
                        == Just [2, 4]


-- ---------------------------------------------------------------
-- Fachada
-- ---------------------------------------------------------------

facadeSuite :: Suite
facadeSuite =
    ( "Fachada de tecnicas"
    ,
        [ checkEq
            "niveles de las tecnicas"
            [1, 2, 3, 4]
            (map techniqueLevel [minBound .. maxBound])

        , check
            "orden de dificultad"
            (NakedPair > LockedCandidates
                && LockedCandidates > HiddenSingle
                && HiddenSingle > NakedSingle)

        , checkEq
            "findNextStep prefiere la tecnica mas facil"
            (Just NakedSingle)
            (fmap stepTechnique
                (findNextStep (stateOf [((0, 0), [1, 2]), ((0, 1), [5])])))

        , checkEq
            "findNextStep sin pasos: Nothing"
            Nothing
            (findNextStep (stateOf []))

        , checkEq
            "findNextStepUpTo limita la dificultad"
            Nothing
            (findNextStepUpTo NakedSingle (stateOf hiddenState))

        , checkEq
            "sin limite encuentra el hidden single"
            (Just HiddenSingle)
            (fmap stepTechnique (findNextStep (stateOf hiddenState)))
        ]
    )


-- ---------------------------------------------------------------
-- Correccion de las tecnicas contra la solucion real
-- ---------------------------------------------------------------

-- Aplica pasos (con tecnicas hasta el limite dado) y comprueba cada uno
-- contra la solucion: las colocaciones deben coincidir con ella y las
-- eliminaciones nunca pueden quitar el digito correcto de una casilla.
-- Devuelve el estado final (aunque se haya atascado) o el primer problema.
verifyRun :: Technique -> Board -> Board -> Either String SolverState
verifyRun limit puzzle solution =
    go 500 (initializeSolverState puzzle)
    where
        go :: Int -> SolverState -> Either String SolverState
        go 0 _ =
            Left "demasiados pasos (posible bucle infinito)"

        go fuel state
            | hasContradiction (stateCandidates state) =
                Left "contradiccion: una casilla se quedo sin candidatos"

            | otherwise =
                case findNextStepUpTo limit state of
                    Nothing ->
                        finish state

                    Just step ->
                        case checkStep step of
                            Just problem ->
                                Left problem

                            Nothing ->
                                case applyStep step state of
                                    Nothing ->
                                        Left ("paso no aplicable: " ++ show step)

                                    Just next ->
                                        go (fuel - 1) next

        finish state
            | countEmpty (stateBoard state) == 0
                && stateBoard state /= solution =
                Left "el tablero final no coincide con la solucion"

            | otherwise =
                Right state

        solutionAt row col =
            join (getCell solution row col)

        checkStep step =
            case stepEffect step of
                Placement (Move row col number)
                    | solutionAt row col == Just number -> Nothing
                    | otherwise ->
                        Just ("colocacion incorrecta: " ++ show step)

                Elimination eliminations
                    | null eliminations ->
                        Just ("paso vacio: " ++ show step)

                    | any
                        (\((row, col), number) -> solutionAt row col == Just number)
                        eliminations ->
                        Just ("elimina un digito de la solucion: " ++ show step)

                    | otherwise -> Nothing


-- Genera un puzzle, calcula su solucion y verifica la ejecucion completa.
verifyGenerated :: Int -> IO (Either String ())
verifyGenerated target = do
    generated <- generateSudoku target

    pure (case generated of
        Nothing ->
            Left (show target ++ " vacias: generateSudoku devolvio Nothing")

        Just puzzle ->
            case solve puzzle of
                Nothing ->
                    Left (show target ++ " vacias: el puzzle no tiene solucion")

                Just solution ->
                    either
                        (\problem -> Left (show target ++ " vacias: " ++ problem))
                        (const (Right ()))
                        (verifyRun maxBound puzzle solution))


emptiesAfter :: Technique -> Board -> Board -> Either String Int
emptiesAfter limit puzzle solution =
    fmap (countEmpty . stateBoard) (verifyRun limit puzzle solution)


correctnessSuite :: Suite
correctnessSuite =
    ( "Correccion de las tecnicas (contra la solucion real)"
    ,
        [ checkRight
            "puzzle de referencia, todas las tecnicas"
            (verifyRun maxBound referencePuzzle referenceSolution)

        , checkEq
            "puzzle de referencia: bastan los singles"
            (Right 0)
            (emptiesAfter HiddenSingle referencePuzzle referenceSolution)

        , checkEq
            "puzzle de Locked Candidates: los singles no bastan"
            (Right True)
            (fmap (> 0) (emptiesAfter HiddenSingle lockedPuzzle lockedSolution))

        , checkEq
            "puzzle de Locked Candidates: se resuelve con Locked Candidates"
            (Right 0)
            (emptiesAfter LockedCandidates lockedPuzzle lockedSolution)

        , checkEq
            "puzzle de Naked Pair: sin Naked Pair se atasca"
            (Right True)
            (fmap (> 0) (emptiesAfter LockedCandidates pairPuzzle pairSolution))

        , checkEq
            "puzzle de Naked Pair: se resuelve con Naked Pair"
            (Right 0)
            (emptiesAfter NakedPair pairPuzzle pairSolution)

        , checkRightIO "puzzles generados (30, 36, 40 y 45 vacias, dos de cada)" $ do
            results <- mapM verifyGenerated (concatMap (replicate 2) [30, 36, 40, 45])
            pure (sequence_ results)
        ]
    )