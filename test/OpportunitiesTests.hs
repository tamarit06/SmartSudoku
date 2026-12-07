module OpportunitiesTests
    ( opportunitiesSuites
    ) where

import Control.Monad (join)
import Data.Maybe (fromMaybe, isJust)

import Harness
import Fixtures
import Sudoku.Types
import Sudoku.Regions
import Sudoku.Board (getCell)
import Sudoku.Logic.Types
import Sudoku.Logic.CandidateState (hasCandidate, initializeCandidateState)
import Sudoku.Logic.Step (applyStep, initializeSolverState)
import Sudoku.Evaluation.Types (Difficulty(..))
import Sudoku.Generator.Intelligent.Types
import Sudoku.Generator.Intelligent.Opportunities
import Sudoku.Generator.Intelligent.Difficulty


opportunitiesSuites :: [Suite]
opportunitiesSuites =
    [ actualSuite
    , selectionSuite
    , creationSuite
    , destructionSuite
    , completionSuite
    , invariantsSuite
    , designSuite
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

fixtureStates :: [CandidateState]
fixtureStates =
    [ initializeCandidateState puzzle | (_, puzzle, _) <- referenceBoards ]

-- Una casilla con un unico candidato.
singleState :: CandidateState
singleState = [((0, 0), [1, 2]), ((0, 1), [5])]

-- El 7 solo cabe en (0,3) dentro de la fila 0.
hiddenState :: CandidateState
hiddenState = [((0, 0), [1, 2]), ((0, 1), [1, 2]), ((0, 3), [1, 7])]

-- Pointing completo: el 5 del bloque 0 solo esta en la fila 0.
pointingState :: CandidateState
pointingState = [((0, 1), [5, 6]), ((0, 2), [5, 7]), ((0, 5), [5, 8])]

-- Claiming completo: el 5 de la fila 0 solo esta en el bloque 1.
claimingState :: CandidateState
claimingState = [((0, 3), [5, 6]), ((0, 4), [5, 7]), ((1, 3), [5, 8])]

-- Naked Pair completo {3,8} con eliminaciones en (0,2) y (0,3).
pairActualState :: CandidateState
pairActualState =
    [ ((0, 0), [3, 8]), ((0, 1), [3, 8])
    , ((0, 2), [3, 5, 8]), ((0, 3), [1, 3])
    ]

-- Dos casillas a las que les falta un candidato para formar el par {3,8}.
npCreateState :: CandidateState
npCreateState = [((0, 0), [3]), ((0, 1), [8]), ((0, 2), [3, 5, 8])]

-- El par {3,8} ya existe en (0,0) y (0,1), y elimina de (0,2).
npExistsState :: CandidateState
npExistsState =
    [((0, 0), [3, 8]), ((0, 1), [3, 8]), ((0, 2), [3, 5, 8])]

-- Los candidatos no caben en ningun par comun.
npConflictState :: CandidateState
npConflictState =
    [((0, 0), [3, 8]), ((0, 1), [3, 9]), ((0, 2), [3, 5])]

-- Casillas que formarian un par, pero sin nadie a quien eliminar.
npNoEliminationState :: CandidateState
npNoEliminationState = [((0, 0), [3]), ((0, 1), [8])]

-- Par {3,8} completo pero sin nadie a quien eliminar.
npExistsNoEliminationState :: CandidateState
npExistsNoEliminationState = [((0, 0), [3, 8]), ((0, 1), [3, 8])]

-- (0,1) ya tiene el 5; a (0,0) y (0,2) les falta para un Pointing.
lockedCreateState :: CandidateState
lockedCreateState =
    [ ((0, 0), [6, 7]), ((0, 1), [5, 6])
    , ((0, 2), [7, 9]), ((0, 5), [5, 8])
    ]

-- Todas las combinaciones de objetivo y dificultad.
allCombinations :: [(GenerationObjective, Difficulty)]
allCombinations =
    [ (objective, difficulty)
    | objective <- [IncreaseDifficulty, DecreaseDifficulty]
    , difficulty <- [Easy, Medium, Hard]
    ]


-- ---------------------------------------------------------------
-- Ayudas
-- ---------------------------------------------------------------

analysisOf
    :: GenerationObjective
    -> Difficulty
    -> CandidateState
    -> OpportunityAnalysis
analysisOf objective difficulty =
    analyzeCandidateState objective (difficultyProfile difficulty)


actualOf :: CandidateState -> [LogicStep]
actualOf =
    actualOpportunities . analysisOf IncreaseDifficulty Medium


potentialsOf
    :: GenerationObjective
    -> Difficulty
    -> CandidateState
    -> [StructuralPotential]
potentialsOf objective difficulty =
    structuralPotentials . analysisOf objective difficulty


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


-- Algun paso elimina ese candidato de esa casilla.
eliminates :: (Position, Int) -> [LogicStep] -> Bool
eliminates elimination =
    any (\step -> elimination `elem` eliminationsOf step)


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


-- Aplica las condiciones de un potencial al estado de candidatos.
applyMissing :: [MissingCondition] -> CandidateState -> CandidateState
applyMissing conditions state =
    foldl applyOne state conditions
    where
        applyOne current (CandidateMustBePresent position number) =
            map (addTo position number) current

        applyOne current (CandidateMustBeAbsent position number) =
            map (removeFrom position number) current

        addTo position number (cell, cellCandidates)
            | cell == position && number `notElem` cellCandidates =
                (cell, cellCandidates ++ [number])
            | otherwise =
                (cell, cellCandidates)

        removeFrom position number (cell, cellCandidates)
            | cell == position =
                (cell, filter (/= number) cellCandidates)
            | otherwise =
                (cell, cellCandidates)


-- ---------------------------------------------------------------
-- Potenciales esperados
-- ---------------------------------------------------------------

nakedPairCreation :: Region -> StructuralPotential
nakedPairCreation region =
    StructuralPotential
        { potentialTechnique = NakedPair
        , potentialPatternType = Nothing
        , potentialSourceRegion = region
        , potentialTargetRegion = Nothing
        , potentialPositions = [(0, 0), (0, 1)]
        , potentialEliminationPositions = [(0, 2)]
        , potentialCandidates = [3, 8]
        , potentialMissingConditions =
            [ CandidateMustBePresent (0, 0) 8
            , CandidateMustBePresent (0, 1) 3
            ]
        }


nakedPairDestruction :: Region -> Position -> Int -> StructuralPotential
nakedPairDestruction region position number =
    StructuralPotential
        { potentialTechnique = NakedPair
        , potentialPatternType = Nothing
        , potentialSourceRegion = region
        , potentialTargetRegion = Nothing
        , potentialPositions = [(0, 0), (0, 1)]
        , potentialEliminationPositions = [(0, 2)]
        , potentialCandidates = [3, 8]
        , potentialMissingConditions =
            [CandidateMustBeAbsent position number]
        }


-- Pointing del 5: bloque 0 hacia la fila 0.
pointingCreation :: [Position] -> [Position] -> StructuralPotential
pointingCreation selected missing =
    StructuralPotential
        { potentialTechnique = LockedCandidates
        , potentialPatternType = Just Pointing
        , potentialSourceRegion = BlockRegion 0
        , potentialTargetRegion = Just (RowRegion 0)
        , potentialPositions = selected
        , potentialEliminationPositions = [(0, 5)]
        , potentialCandidates = [5]
        , potentialMissingConditions =
            [ CandidateMustBePresent position 5 | position <- missing ]
        }


pointingDestruction :: Position -> StructuralPotential
pointingDestruction position =
    StructuralPotential
        { potentialTechnique = LockedCandidates
        , potentialPatternType = Just Pointing
        , potentialSourceRegion = BlockRegion 0
        , potentialTargetRegion = Just (RowRegion 0)
        , potentialPositions = [(0, 1), (0, 2)]
        , potentialEliminationPositions = [(0, 5)]
        , potentialCandidates = [5]
        , potentialMissingConditions =
            [CandidateMustBeAbsent position 5]
        }


-- Claiming del 5 hacia el bloque 1.
claimingDestruction
    :: Region -> [Position] -> [Position] -> Position -> StructuralPotential
claimingDestruction source positions eliminations position =
    StructuralPotential
        { potentialTechnique = LockedCandidates
        , potentialPatternType = Just Claiming
        , potentialSourceRegion = source
        , potentialTargetRegion = Just (BlockRegion 1)
        , potentialPositions = positions
        , potentialEliminationPositions = eliminations
        , potentialCandidates = [5]
        , potentialMissingConditions =
            [CandidateMustBeAbsent position 5]
        }


-- Potenciales de Pointing del 5 del bloque 0 hacia la fila 0.
isBlock0Row0For5 :: StructuralPotential -> Bool
isBlock0Row0For5 potential =
    potentialPatternType potential == Just Pointing
        && potentialSourceRegion potential == BlockRegion 0
        && potentialTargetRegion potential == Just (RowRegion 0)
        && potentialCandidates potential == [5]


-- ---------------------------------------------------------------
-- Oportunidades reales
-- ---------------------------------------------------------------

actualSuite :: Suite
actualSuite =
    ( "Opportunities: oportunidades reales"
    , staticTests ++ concatMap boardTests referenceBoards
    )
    where
        staticTests =
            [ check
                "estado vacio: sin oportunidades ni potenciales"
                (all
                    (\(objective, difficulty) ->
                        analysisOf objective difficulty []
                            == OpportunityAnalysis [] [])
                    allCombinations)

            , checkEq
                "tablero completo: sin oportunidades ni potenciales"
                (OpportunityAnalysis [] [])
                (analyzeOpportunities
                    IncreaseDifficulty
                    (difficultyProfile Medium)
                    referenceSolution)

            , check
                "analyzeOpportunities = analyzeCandidateState . initializeCandidateState"
                (all
                    (\(objective, difficulty) ->
                        analyzeOpportunities
                            objective
                            (difficultyProfile difficulty)
                            referencePuzzle
                            == analysisOf
                                objective
                                difficulty
                                (initializeCandidateState referencePuzzle))
                    allCombinations)

            , check
                "las oportunidades reales no dependen del objetivo ni del perfil"
                (all
                    (\state ->
                        all
                            (\(objective, difficulty) ->
                                actualOpportunities
                                    (analysisOf objective difficulty state)
                                    == actualOf state)
                            allCombinations)
                    fixtureStates)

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
                    (actualOf hiddenState))

            , check
                "detecta el Pointing: elimina el 5 de (0,5)"
                (any
                    (\step ->
                        stepTechnique step == LockedCandidates
                            && ((0, 5), 5) `elem` eliminationsOf step)
                    (actualOf pointingState))

            , check
                "detecta el Claiming: elimina el 5 de (1,3)"
                (eliminates ((1, 3), 5) (actualOf claimingState))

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
                    (actualOf pairActualState))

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
                steps = actualOf (initializeCandidateState puzzle)
                state = initializeSolverState puzzle


-- ---------------------------------------------------------------
-- Seleccion segun objetivo y perfil
-- ---------------------------------------------------------------

selectionSuite :: Suite
selectionSuite =
    ( "Opportunities: potenciales segun objetivo y perfil"
    ,
        [ check
            "aumentar con perfil Facil: no hay nada que crear"
            (all
                (null . potentialsOf IncreaseDifficulty Easy)
                ([npCreateState, lockedCreateState] ++ fixtureStates))

        , check
            "reducir con perfil Dificil: no hay nada que destruir"
            (all
                (null . potentialsOf DecreaseDifficulty Hard)
                ([npExistsState, pointingState, claimingState] ++ fixtureStates))

        , check
            "aumentar con perfil Medio: solo Locked Candidates"
            (all
                (all ((== LockedCandidates) . potentialTechnique)
                    . potentialsOf IncreaseDifficulty Medium)
                ([npCreateState, lockedCreateState] ++ fixtureStates))

        , check
            "aumentar con perfil Medio: hay potenciales en el estado de Locked"
            (not (null (potentialsOf IncreaseDifficulty Medium lockedCreateState)))

        , check
            "aumentar con perfil Dificil: solo Naked Pair"
            (all
                (all ((== NakedPair) . potentialTechnique)
                    . potentialsOf IncreaseDifficulty Hard)
                ([npCreateState, lockedCreateState] ++ fixtureStates))

        , check
            "aumentar con perfil Dificil: hay potenciales en el estado de par"
            (not (null (potentialsOf IncreaseDifficulty Hard npCreateState)))

        , check
            "reducir con perfil Medio: solo Naked Pair"
            (all
                (all ((== NakedPair) . potentialTechnique)
                    . potentialsOf DecreaseDifficulty Medium)
                ([npExistsState, pointingState, claimingState] ++ fixtureStates))

        , checkEq
            "reducir con perfil Medio: un Pointing se tolera, no hay potenciales"
            []
            (potentialsOf DecreaseDifficulty Medium pointingState)

        , check
            "reducir con perfil Facil: destruye Locked Candidates"
            (let potentials = potentialsOf DecreaseDifficulty Easy pointingState
             in not (null potentials)
                && all ((== LockedCandidates) . potentialTechnique) potentials)

        , check
            "reducir con perfil Facil: destruye Naked Pair"
            (let potentials = potentialsOf DecreaseDifficulty Easy npExistsState
             in not (null potentials)
                && all ((== NakedPair) . potentialTechnique) potentials)
        ]
    )


-- ---------------------------------------------------------------
-- Creacion
-- ---------------------------------------------------------------

creationSuite :: Suite
creationSuite =
    ( "Opportunities: potenciales de creacion"
    ,
        [ checkEq
            "Naked Pair: a dos casillas les falta un candidato"
            [nakedPairCreation (RowRegion 0), nakedPairCreation (BlockRegion 0)]
            (potentialsOf IncreaseDifficulty Hard npCreateState)

        , checkEq
            "Naked Pair: si el par ya existe no es un potencial de creacion"
            []
            (potentialsOf IncreaseDifficulty Hard npExistsState)

        , checkEq
            "Naked Pair: no se pueden quitar candidatos existentes"
            []
            (potentialsOf IncreaseDifficulty Hard npConflictState)

        , checkEq
            "Naked Pair: hace falta alguien a quien eliminar"
            []
            (potentialsOf IncreaseDifficulty Hard npNoEliminationState)

        , checkEq
            "Pointing: tres formas de completar el 5 del bloque 0 hacia la fila 0"
            [ pointingCreation [(0, 0), (0, 1)] [(0, 0)]
            , pointingCreation [(0, 1), (0, 2)] [(0, 2)]
            , pointingCreation [(0, 0), (0, 1), (0, 2)] [(0, 0), (0, 2)]
            ]
            (filter
                isBlock0Row0For5
                (potentialsOf IncreaseDifficulty Medium lockedCreateState))

        , check
            "Pointing: un patron ya completo no se propone con las mismas casillas"
            (not (any
                (\potential ->
                    isBlock0Row0For5 potential
                        && potentialPositions potential == [(0, 1), (0, 2)])
                (potentialsOf IncreaseDifficulty Medium pointingState)))
        ]
    )


-- ---------------------------------------------------------------
-- Destruccion
-- ---------------------------------------------------------------

destructionSuite :: Suite
destructionSuite =
    ( "Opportunities: potenciales de destruccion"
    ,
        [ checkEq
            "Naked Pair: una alternativa por candidato de cada casilla y region"
            [ nakedPairDestruction region position number
            | region <- [RowRegion 0, BlockRegion 0]
            , (position, number)
                <- [((0, 0), 3), ((0, 0), 8), ((0, 1), 3), ((0, 1), 8)]
            ]
            (potentialsOf DecreaseDifficulty Medium npExistsState)

        , checkEq
            "Naked Pair: Facil y Medio destruyen lo mismo aqui"
            (potentialsOf DecreaseDifficulty Medium npExistsState)
            (potentialsOf DecreaseDifficulty Easy npExistsState)

        , checkEq
            "Naked Pair: sin eliminaciones no hay nada que destruir"
            []
            (potentialsOf DecreaseDifficulty Medium npExistsNoEliminationState)

        , checkEq
            "Naked Pair: candidatos distintos no son un par"
            []
            (potentialsOf DecreaseDifficulty Medium npConflictState)

        , checkEq
            "Pointing: una alternativa por casilla del patron"
            [pointingDestruction (0, 1), pointingDestruction (0, 2)]
            (potentialsOf DecreaseDifficulty Easy pointingState)

        , checkEq
            "Claiming: fila y columna que reclaman el bloque 1"
            [ claimingDestruction
                (RowRegion 0) [(0, 3), (0, 4)] [(1, 3)] (0, 3)
            , claimingDestruction
                (RowRegion 0) [(0, 3), (0, 4)] [(1, 3)] (0, 4)
            , claimingDestruction
                (ColumnRegion 3) [(0, 3), (1, 3)] [(0, 4)] (0, 3)
            , claimingDestruction
                (ColumnRegion 3) [(0, 3), (1, 3)] [(0, 4)] (1, 3)
            ]
            (potentialsOf DecreaseDifficulty Easy claimingState)
        ]
    )


-- ---------------------------------------------------------------
-- Completar un potencial lo convierte en realidad
-- ---------------------------------------------------------------

completionSuite :: Suite
completionSuite =
    ( "Opportunities: cumplir las condiciones cambia las oportunidades"
    ,
        [ check
            "completar un par de creacion produce un Naked Pair real"
            (all
                (\potential ->
                    let steps = actualOf (completed potential npCreateState)
                    in eliminates ((0, 2), 3) steps
                        && eliminates ((0, 2), 8) steps)
                (potentialsOf IncreaseDifficulty Hard npCreateState))

        , check
            "completar un Pointing de creacion produce un Pointing real"
            (all
                (\potential ->
                    eliminates
                        ((0, 5), 5)
                        (actualOf (completed potential lockedCreateState)))
                (filter
                    isBlock0Row0For5
                    (potentialsOf IncreaseDifficulty Medium lockedCreateState)))

        , check
            "romper un Naked Pair de destruccion elimina el Naked Pair"
            (all
                (\potential ->
                    null
                        [ ()
                        | step <- actualOf (completed potential npExistsState)
                        , stepTechnique step == NakedPair
                        ])
                (potentialsOf DecreaseDifficulty Medium npExistsState))

        , check
            "romper un Pointing de destruccion elimina sus eliminaciones"
            (all
                (destructionWorks pointingState)
                (potentialsOf DecreaseDifficulty Easy pointingState))

        , check
            "romper un Claiming de destruccion elimina sus eliminaciones"
            (all
                (destructionWorks claimingState)
                (potentialsOf DecreaseDifficulty Easy claimingState))
        ]
    )
    where
        completed potential =
            applyMissing (potentialMissingConditions potential)


-- Tras cumplir la condicion, ningun paso elimina ese numero de las
-- casillas que el patron eliminaba.
destructionWorks :: CandidateState -> StructuralPotential -> Bool
destructionWorks state potential =
    case potentialCandidates potential of
        [number] ->
            let modified =
                    applyMissing (potentialMissingConditions potential) state
                steps = actualOf modified
            in not
                (any
                    (\position -> eliminates (position, number) steps)
                    (potentialEliminationPositions potential))

        _ ->
            False


-- ---------------------------------------------------------------
-- Invariantes sobre puzzles reales
-- ---------------------------------------------------------------

invariantsSuite :: Suite
invariantsSuite =
    ( "Opportunities: invariantes en puzzles reales"
    , concatMap boardTests referenceBoards
    )
    where
        boardTests (name, puzzle, _) =
            [ check
                (name ++ ": los potenciales de creacion son coherentes")
                (all
                    (validCreation state)
                    (creation Medium ++ creation Hard))

            , check
                (name ++ ": los potenciales de destruccion son coherentes")
                (all
                    (validDestruction state steps)
                    (destruction Easy ++ destruction Medium))
            ]
            where
                state = initializeCandidateState puzzle
                steps = actualOf state
                creation difficulty =
                    potentialsOf IncreaseDifficulty difficulty state
                destruction difficulty =
                    potentialsOf DecreaseDifficulty difficulty state


candidatesAt :: CandidateState -> Position -> [Int]
candidatesAt state position =
    fromMaybe [] (lookup position state)


presentConditions :: StructuralPotential -> [(Position, Int)]
presentConditions potential =
    [ (position, number)
    | CandidateMustBePresent position number
        <- potentialMissingConditions potential
    ]


absentConditions :: StructuralPotential -> [(Position, Int)]
absentConditions potential =
    [ (position, number)
    | CandidateMustBeAbsent position number
        <- potentialMissingConditions potential
    ]


-- Un potencial de creacion solo pide candidatos que faltan.
validCreation :: CandidateState -> StructuralPotential -> Bool
validCreation state potential =
    not (null positions)
        && not (null eliminationPositions)
        && not (null present)
        && null (absentConditions potential)
        && all
            (\(position, number) ->
                not (has position number) && position `elem` positions)
            present
        && shapeIsValid
    where
        positions = potentialPositions potential
        candidates = potentialCandidates potential
        eliminationPositions = potentialEliminationPositions potential
        present = presentConditions potential
        has position number = hasCandidate state position number

        shapeIsValid =
            case potentialTechnique potential of
                NakedPair ->
                    length positions == 2
                        && length candidates == 2
                        && all
                            (\position ->
                                all
                                    (`elem` candidates)
                                    (candidatesAt state position))
                            positions

                LockedCandidates ->
                    lockedShape

                _ ->
                    False

        lockedShape =
            case (candidates, potentialTargetRegion potential) of
                ([number], Just target) ->
                    let sourcePositions =
                            regionPositions (potentialSourceRegion potential)
                        targetPositions = regionPositions target
                    in length positions `elem` [2, 3]
                        && all
                            (\position ->
                                position `elem` sourcePositions
                                    && position `elem` targetPositions)
                            positions
                        && all
                            (`elem` positions)
                            [ position
                            | position <- sourcePositions
                            , has position number
                            ]
                        && all
                            (\position ->
                                position `elem` targetPositions
                                    && position `notElem` sourcePositions
                                    && has position number)
                            eliminationPositions

                _ ->
                    False


-- Un potencial de destruccion solo quita candidatos que existen y
-- corresponde a una oportunidad real.
validDestruction
    :: CandidateState
    -> [LogicStep]
    -> StructuralPotential
    -> Bool
validDestruction state steps potential =
    not (null eliminationPositions)
        && not (null absent)
        && null (presentConditions potential)
        && all
            (\(position, number) ->
                hasCandidate state position number
                    && position `elem` positions)
            absent
        && corresponds
    where
        positions = potentialPositions potential
        candidates = potentialCandidates potential
        eliminationPositions = potentialEliminationPositions potential
        absent = absentConditions potential

        corresponds =
            case potentialTechnique potential of
                LockedCandidates ->
                    case candidates of
                        [number] ->
                            all
                                (\position ->
                                    eliminates (position, number) steps)
                                eliminationPositions

                        _ ->
                            False

                NakedPair ->
                    all
                        (\position ->
                            any
                                (\number ->
                                    eliminates (position, number) steps)
                                candidates)
                        eliminationPositions

                _ ->
                    False


-- ---------------------------------------------------------------
-- Propiedades de diseno
-- ---------------------------------------------------------------

designSuite :: Suite
designSuite =
    ( "Opportunities: propiedades de diseno"
    , map placedNumberTest referenceBoards
    )
    where
        -- Un Pointing o Claiming no puede crearse para un numero que ya esta
        -- colocado en la region origen: no tiene candidatos alli.
        placedNumberTest (name, puzzle, _) =
            check
                (name ++ ": creacion de Locked Candidates solo con numeros no colocados")
                (null
                    [ potential
                    | potential
                        <- potentialsOf
                            IncreaseDifficulty
                            Medium
                            (initializeCandidateState puzzle)
                    , [number] <- [potentialCandidates potential]
                    , placedIn puzzle (potentialSourceRegion potential) number
                    ])

        placedIn board region number =
            any
                (\(row, col) -> join (getCell board row col) == Just number)
                (regionPositions region)