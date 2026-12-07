module IntelligentTests
    ( intelligentSuites
    ) where

import Control.Monad (join)
import Data.Maybe (isJust)

import Harness
import Fixtures
import Sudoku.Types
import Sudoku.Regions
import Sudoku.Board (getCell)
import Sudoku.Logic.Types
import Sudoku.Logic.CandidateState (hasCandidate, initializeCandidateState)
import Sudoku.Logic.Step (applyStep, initializeSolverState)
import Sudoku.Evaluation.Types
import Sudoku.Evaluation.Evaluator (evaluate)
import Sudoku.Generator.Intelligent.Types
import Sudoku.Generator.Intelligent.Opportunities
import Sudoku.Generator.Intelligent.Difficulty


intelligentSuites :: [Suite]
intelligentSuites =
    [ opportunitiesSuite
    , potentialsSuite
    , difficultyProfileSuite
    ]


-- ---------------------------------------------------------------
-- Datos de prueba
-- ---------------------------------------------------------------

-- (nombre, puzzle, solucion)
referenceBoards :: [(String, Board, Board)]
referenceBoards =
    [ ("referencia", referencePuzzle, referenceSolution)
    , ("Locked Candidates", lockedPuzzle, lockedSolution)
    , ("Naked Pair", pairPuzzle, pairSolution)
    , ("experto", expertPuzzle, expertSolution)
    ]

-- Una casilla con un unico candidato.
singleState :: CandidateState
singleState = [((0, 0), [1, 2]), ((0, 1), [5])]

-- El 7 solo cabe en (0,3) dentro de la fila 0.
hiddenOpportunityState :: CandidateState
hiddenOpportunityState =
    [((0, 0), [1, 2]), ((0, 1), [1, 2]), ((0, 3), [1, 7])]

-- El 5 del bloque 0 solo esta en la fila 0 (Pointing completo).
pointingOpportunityState :: CandidateState
pointingOpportunityState =
    [((0, 1), [5, 6]), ((0, 2), [5, 7]), ((0, 5), [5, 8])]

-- Par {3,8} completo en (0,0) y (0,1).
pairOpportunityState :: CandidateState
pairOpportunityState =
    [ ((0, 0), [3, 8]), ((0, 1), [3, 8])
    , ((0, 2), [3, 5, 8]), ((0, 3), [1, 3])
    ]

-- Par {3,8} en (0,0) y (0,1) con un candidato sobrante cada una.
extraCandidatesState :: CandidateState
extraCandidatesState =
    [((0, 0), [3, 8, 9]), ((0, 1), [3, 8, 4]), ((0, 2), [3, 5, 8])]

-- El potencial esta entre (0,1) y (0,2), que NO son la primera casilla
-- de la fila.
notFirstCellState :: CandidateState
notFirstCellState =
    [ ((0, 0), [1, 6]), ((0, 1), [3, 8, 9])
    , ((0, 2), [3, 8, 4]), ((0, 3), [3, 8, 5])
    ]

-- Potenciales Pointing y Claiming del 5 (cada uno con un 5 que sobra).
lockedPotentialState :: CandidateState
lockedPotentialState =
    [ ((0, 1), [5, 6]), ((0, 2), [5, 7])
    , ((1, 1), [5, 9]), ((0, 5), [5, 8])
    ]


-- ---------------------------------------------------------------
-- Ayudas
-- ---------------------------------------------------------------

eliminationsOf :: LogicStep -> [(Position, Int)]
eliminationsOf step =
    case stepEffect step of
        Elimination eliminations -> eliminations
        Placement _ -> []


placementOf :: LogicStep -> Maybe Move
placementOf step =
    case stepEffect step of
        Placement move -> Just move
        Elimination _ -> Nothing


actualOf :: CandidateState -> [LogicStep]
actualOf = actualOpportunities . analyzeCandidateState


potentialsOf :: CandidateState -> [StructuralPotential]
potentialsOf = structuralPotentials . analyzeCandidateState


-- Un paso es coherente con la solucion si coloca el digito correcto
-- o si nunca elimina el digito correcto de una casilla.
agreesWithSolution :: Board -> LogicStep -> Bool
agreesWithSolution solution step =
    case stepEffect step of
        Placement (Move row col number) ->
            solutionAt row col == Just number

        Elimination eliminations ->
            not (null eliminations)
                && all
                    (\((row, col), number) -> solutionAt row col /= Just number)
                    eliminations
    where
        solutionAt row col = join (getCell solution row col)


-- ---------------------------------------------------------------
-- Oportunidades reales
-- ---------------------------------------------------------------

opportunitiesSuite :: Suite
opportunitiesSuite =
    ( "Opportunities: oportunidades reales"
    , staticTests ++ concatMap boardTests referenceBoards
    )
    where
        staticTests =
            [ checkEq
                "estado vacio: sin oportunidades ni potenciales"
                (OpportunityAnalysis [] [])
                (analyzeCandidateState [])

            , checkEq
                "tablero completo: sin oportunidades ni potenciales"
                (OpportunityAnalysis [] [])
                (analyzeOpportunities referenceSolution)

            , check
                "analyzeOpportunities = analyzeCandidateState . initializeCandidateState"
                (analyzeOpportunities referencePuzzle
                    == analyzeCandidateState (initializeCandidateState referencePuzzle))

            , check
                "detecta el Naked Single"
                (any
                    (\step ->
                        stepTechnique step == NakedSingle
                            && placementOf step == Just (Move 0 1 5))
                    (actualOf singleState))

            , check
                "detecta el Hidden Single"
                (any
                    (\step ->
                        stepTechnique step == HiddenSingle
                            && placementOf step == Just (Move 0 3 7))
                    (actualOf hiddenOpportunityState))

            , check
                "detecta el Pointing: elimina el 5 de (0,5)"
                (any
                    (\step ->
                        stepTechnique step == LockedCandidates
                            && ((0, 5), 5) `elem` eliminationsOf step)
                    (actualOf pointingOpportunityState))

            , check
                "detecta el Naked Pair: elimina 3 y 8 de (0,2) y 3 de (0,3)"
                (all
                    (`elem` nakedPairEliminations)
                    [((0, 2), 3), ((0, 2), 8), ((0, 3), 3)])
            ]

        nakedPairEliminations =
            concatMap
                eliminationsOf
                (filter
                    ((== NakedPair) . stepTechnique)
                    (actualOf pairOpportunityState))

        boardTests (name, puzzle, solution) =
            [ check
                (name ++ ": hay al menos una oportunidad")
                (not (null steps))

            , check
                (name ++ ": todas las oportunidades coinciden con la solucion")
                (all (agreesWithSolution solution) steps)

            , check
                (name ++ ": todas las oportunidades son aplicables y cambian el estado")
                (all (\step -> isJust (applyStep step state)) steps)
            ]
            where
                steps = actualOpportunities (analyzeOpportunities puzzle)
                state = initializeSolverState puzzle


-- ---------------------------------------------------------------
-- Potenciales estructurales
-- ---------------------------------------------------------------

potentialsSuite :: Suite
potentialsSuite =
    ( "Opportunities: potenciales estructurales"
    , staticTests ++ concatMap boardTests referenceBoards
    )
    where
        staticTests =
            [ check
                "Naked Pair potencial: dos casillas con candidatos sobrantes"
                (any
                    (isNakedPairPotential
                        (RowRegion 0)
                        [(0, 0), (0, 1)]
                        [RemoveCandidateForPotential (0, 0) 9
                        , RemoveCandidateForPotential (0, 1) 4]
                        [(0, 2)])
                    (potentialsOf extraCandidatesState))

            -- Falla si solo se consideran pares que incluyen la primera
            -- casilla de la region.
            , check
                "Naked Pair potencial: pares que no incluyen la primera casilla"
                (any
                    (isNakedPairPotential
                        (RowRegion 0)
                        [(0, 1), (0, 2)]
                        [RemoveCandidateForPotential (0, 1) 9
                        , RemoveCandidateForPotential (0, 2) 4]
                        [(0, 3)])
                    (potentialsOf notFirstCellState))

            , check
                "un Naked Pair ya completo no es un potencial"
                (not (any
                    (\potential ->
                        potentialTechnique potential == NakedPair
                            && potentialPositions potential == [(0, 0), (0, 1)])
                    (potentialsOf pairOpportunityState)))

            , checkEq
                "un Pointing ya completo no es un potencial"
                []
                (potentialsOf pointingOpportunityState)

            , check
                "locked: no hay potenciales de Naked Pair"
                (null
                    [ potential
                    | potential <- potentialsOf lockedPotentialState
                    , potentialTechnique potential == NakedPair
                    ])

            , check
                "Pointing potencial: bloque 0 apunta a la fila 0"
                (any isPointingPotential (potentialsOf lockedPotentialState))

            , check
                "Claiming potencial: fila 0 reclama el bloque 0"
                (any isClaimingPotential (potentialsOf lockedPotentialState))

            , check
                "experto: hay potenciales estructurales"
                (not (null (potentialsOf (initializeCandidateState expertPuzzle))))
            ]

        isNakedPairPotential region positions missing eliminationPositions potential =
            potentialTechnique potential == NakedPair
                && potentialSourceRegion potential == region
                && potentialPositions potential == positions
                && potentialCandidates potential == [3, 8]
                && potentialMissingConditions potential == missing
                && potentialEliminationPositions potential == eliminationPositions

        isPointingPotential potential =
            potentialTechnique potential == LockedCandidates
                && potentialPatternType potential == Just Pointing
                && potentialSourceRegion potential == BlockRegion 0
                && potentialTargetRegion potential == Just (RowRegion 0)
                && potentialPositions potential == [(0, 1), (0, 2), (1, 1)]
                && potentialCandidates potential == [5]
                && potentialEliminationPositions potential == [(0, 5)]
                && potentialMissingConditions potential
                    == [RemoveCandidateForPotential (1, 1) 5]

        isClaimingPotential potential =
            potentialTechnique potential == LockedCandidates
                && potentialPatternType potential == Just Claiming
                && potentialSourceRegion potential == RowRegion 0
                && potentialTargetRegion potential == Just (BlockRegion 0)
                && potentialPositions potential == [(0, 1), (0, 2), (0, 5)]
                && potentialCandidates potential == [5]
                && potentialEliminationPositions potential == [(1, 1)]
                && potentialMissingConditions potential
                    == [RemoveCandidateForPotential (0, 5) 5]

        boardTests (name, puzzle, _) =
            [ check
                (name ++ ": todos los potenciales son coherentes")
                (all (validPotential state) (potentialsOf state))
            ]
            where
                state = initializeCandidateState puzzle


-- Comprueba las invariantes de un potencial respecto a un estado.
validPotential :: CandidateState -> StructuralPotential -> Bool
validPotential state potential =
    case potentialTechnique potential of
        NakedPair        -> validNakedPair
        LockedCandidates -> validLocked
        _                -> False
    where
        positions = potentialPositions potential
        candidates = potentialCandidates potential
        eliminationPositions = potentialEliminationPositions potential
        sourcePositions = regionPositions (potentialSourceRegion potential)

        missing =
            [ (position, number)
            | RemoveCandidateForPotential position number
                <- potentialMissingConditions potential
            ]

        has position number = hasCandidate state position number

        validNakedPair =
            length positions == 2
                && length candidates == 2
                && all (\position -> all (has position) candidates) positions
                && all (`elem` sourcePositions) positions
                && not (null eliminationPositions)
                && all (`elem` sourcePositions) eliminationPositions
                && all (`notElem` positions) eliminationPositions
                && all
                    (\position -> any (has position) candidates)
                    eliminationPositions
                && not (null missing)
                && all
                    (\(position, number) ->
                        position `elem` positions
                            && number `notElem` candidates
                            && has position number)
                    missing

        validLocked =
            case (candidates, potentialTargetRegion potential) of
                ([number], Just target) ->
                    let targetPositions = regionPositions target
                    in isJust (potentialPatternType potential)
                        && all (\position -> has position number) positions
                        && length (filter (`elem` targetPositions) positions)
                            `elem` [2, 3]
                        && not (null eliminationPositions)
                        && all
                            (\position ->
                                position `elem` targetPositions
                                    && has position number
                                    && position `notElem` positions)
                            eliminationPositions
                        && not (null missing)
                        && all
                            (\(position, missingNumber) ->
                                missingNumber == number
                                    && position `elem` positions
                                    && position `notElem` targetPositions)
                            missing

                _ -> False


-- ---------------------------------------------------------------
-- Perfiles de dificultad
-- ---------------------------------------------------------------

-- Evaluacion artificial para probar cada condicion por separado.
evaluationWith :: Difficulty -> LogicOutcome -> [Technique] -> Evaluation
evaluationWith difficulty outcome techniques =
    Evaluation
        { evaluationDifficulty = difficulty
        , evaluationOutcome = outcome
        , evaluationSteps = map dummyStep techniques
        , evaluationHardest =
            if null techniques then Nothing else Just (maximum techniques)
        , evaluationCounts = []
        }
    where
        dummyStep technique =
            LogicStep
                { stepTechnique = technique
                , stepRegion = Nothing
                , stepEffect = Placement (Move 0 0 1)
                }


matches :: Difficulty -> Evaluation -> Bool
matches difficulty =
    matchesDifficultyProfile (difficultyProfile difficulty)


matchesFor :: Difficulty -> Board -> Either EvaluationError Bool
matchesFor difficulty board =
    fmap (matches difficulty) (evaluate board)


difficultyProfileSuite :: Suite
difficultyProfileSuite =
    ( "Difficulty: perfiles de dificultad"
    ,
        [ checkEq
            "perfil Facil"
            (DifficultyProfile Easy [NakedSingle, HiddenSingle])
            (difficultyProfile Easy)

        , checkEq
            "perfil Medio"
            (DifficultyProfile Medium [LockedCandidates])
            (difficultyProfile Medium)

        , checkEq
            "perfil Dificil"
            (DifficultyProfile Hard [NakedPair])
            (difficultyProfile Hard)

        -- Falla mientras difficultyProfile no tenga caso para Expert.
        , checkEq
            "difficultyProfile Expert no revienta"
            Expert
            (profileDifficulty (difficultyProfile Expert))

        , checkEq
            "tecnicas permitidas: Facil"
            [NakedSingle, HiddenSingle]
            (allowedTechniques Easy)

        , checkEq
            "tecnicas permitidas: Medio"
            [NakedSingle, HiddenSingle, LockedCandidates]
            (allowedTechniques Medium)

        , checkEq
            "tecnicas permitidas: Dificil"
            [NakedSingle, HiddenSingle, LockedCandidates, NakedPair]
            (allowedTechniques Hard)

        , checkEq
            "tecnicas permitidas: Experto (todas)"
            [NakedSingle, HiddenSingle, LockedCandidates, NakedPair]
            (allowedTechniques Expert)

        , checkEq
            "referencia cumple el perfil Facil"
            (Right True)
            (matchesFor Easy referencePuzzle)

        , checkEq
            "referencia no cumple Medio ni Dificil"
            (Right [False, False])
            (mapM (`matchesFor` referencePuzzle) [Medium, Hard])

        , checkEq
            "Locked cumple el perfil Medio"
            (Right True)
            (matchesFor Medium lockedPuzzle)

        , checkEq
            "Locked no cumple Facil ni Dificil"
            (Right [False, False])
            (mapM (`matchesFor` lockedPuzzle) [Easy, Hard])

        , checkEq
            "Pair cumple el perfil Dificil"
            (Right True)
            (matchesFor Hard pairPuzzle)

        , checkEq
            "Pair no cumple Facil ni Medio"
            (Right [False, False])
            (mapM (`matchesFor` pairPuzzle) [Easy, Medium])

        , checkEq
            "experto no cumple ningun perfil"
            (Right [False, False, False])
            (mapM (`matchesFor` expertPuzzle) [Easy, Medium, Hard])

        , checkEq
            "un tablero completo no cumple Facil (no usa ninguna tecnica)"
            (Right False)
            (matchesFor Easy referenceSolution)

        , check
            "cumple: resuelto con singles"
            (matches Easy
                (evaluationWith Easy SolvedByLogic [NakedSingle, HiddenSingle]))

        , check
            "no cumple si no se resolvio por logica"
            (not (matches Easy (evaluationWith Easy (Stuck 3) [NakedSingle])))

        , check
            "no cumple si la dificultad evaluada es otra"
            (not (matches Easy (evaluationWith Medium SolvedByLogic [NakedSingle])))

        , check
            "no cumple si usa una tecnica no permitida"
            (not (matches Easy
                (evaluationWith Easy SolvedByLogic [NakedSingle, NakedPair])))

        , check
            "Medio exige usar Locked Candidates"
            (not (matches Medium
                (evaluationWith Medium SolvedByLogic [NakedSingle, HiddenSingle])))

        , check
            "Medio con Locked Candidates cumple"
            (matches Medium
                (evaluationWith Medium SolvedByLogic [NakedSingle, LockedCandidates]))
        ]
    )