
module IntelligentTests
    ( intelligentSuites
    ) where

import Harness
import Fixtures

import Sudoku.Types
import Sudoku.Board (isValidBoard)
import Sudoku.Solver.Uniqueness (countSolutions)

import Sudoku.Logic.Types
import Sudoku.Evaluation.Types
import Sudoku.Evaluation.Evaluator (evaluate)
import Sudoku.Evaluation.Scoring (calculateScore)

import Sudoku.Generator.Intelligent.Types
    ( SearchConfig(..)
    , GenerationResult(..)
    )

import Sudoku.Generator.Intelligent.Difficulty

import Sudoku.Generator.Intelligent.Intelligent
    ( generateIntelligentSudoku
    )


-- ============================================================
-- SUITES
-- ============================================================

intelligentSuites :: [Suite]
intelligentSuites =
    [ difficultyProfileSuite
    , generatorContractSuite
    , generatorValiditySuite
    , generatorDifficultySuite
    ]


-- ============================================================
-- AYUDAS PARA LAS PRUEBAS DE DIFICULTAD
-- ============================================================

-- Evaluacion artificial para probar cada condicion por separado.
-- La dificultad puede ser Nothing si no se pudo clasificar.
evaluationWith
    :: Maybe Difficulty
    -> LogicOutcome
    -> [Technique]
    -> Evaluation

evaluationWith difficulty outcome techniques =
    Evaluation
        { evaluationDifficulty = difficulty
        , evaluationOutcome = outcome
        , evaluationSteps = steps
        , evaluationHardest =
            if null techniques then Nothing else Just (maximum techniques)
        , evaluationCounts = []
        , evaluationScore = calculateScore steps
        }
    where
        steps = map dummyStep techniques

        dummyStep technique =
            LogicStep
                { stepTechnique = technique
                , stepRegion = Nothing
                , stepEffect = Placement (Move 0 0 1)
                }


-- Comprueba si una evaluacion cumple un perfil.
-- Recibe Difficulty porque el perfil siempre tiene un nivel concreto.
matches :: Difficulty -> Evaluation -> Bool
matches difficulty =
    matchesDifficultyProfile (difficultyProfile difficulty)


-- Evalua un tablero real y comprueba su perfil.
matchesFor :: Difficulty -> Board -> Either EvaluationError Bool
matchesFor difficulty board =
    fmap (matches difficulty) (evaluate board)


-- ============================================================
-- 1. PERFILES DE DIFICULTAD
-- ============================================================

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

        -- Comprobacion con tableros reales.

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
            "un tablero completo no cumple Facil"
            (Right False)
            (matchesFor Easy referenceSolution)

        -- Evaluaciones artificiales: condiciones individuales.

        , check
            "cumple: resuelto con singles"
            (matches Easy
                (evaluationWith
                    (Just Easy)
                    SolvedByLogic
                    [NakedSingle, HiddenSingle]
                )
            )

        , check
            "no cumple si no se resolvio por logica"
            (not (matches Easy
                (evaluationWith
                    (Just Easy)
                    (Stuck 3)
                    [NakedSingle]
                )
            ))

        , check
            "no cumple si la dificultad evaluada es otra"
            (not (matches Easy
                (evaluationWith
                    (Just Medium)
                    SolvedByLogic
                    [NakedSingle]
                )
            ))

        , check
            "no cumple si la dificultad no pudo clasificarse"
            (not (matches Easy
                (evaluationWith
                    Nothing
                    (Stuck 3)
                    [NakedSingle]
                )
            ))

        , check
            "no cumple si usa una tecnica no permitida"
            (not (matches Easy
                (evaluationWith
                    (Just Easy)
                    SolvedByLogic
                    [NakedSingle, NakedPair]
                )
            ))

        , check
            "Medio exige usar Locked Candidates"
            (not (matches Medium
                (evaluationWith
                    (Just Medium)
                    SolvedByLogic
                    [NakedSingle, HiddenSingle]
                )
            ))

        , check
            "Medio con Locked Candidates cumple"
            (matches Medium
                (evaluationWith
                    (Just Medium)
                    SolvedByLogic
                    [NakedSingle, LockedCandidates]
                )
            )
        ]
    )


-- ============================================================
-- CONFIGURACION DEL GENERADOR PARA LAS PRUEBAS
-- ============================================================

testConfig :: SearchConfig
testConfig =
    SearchConfig
        { beamWidth = 5
        , maxDepth = 8
        , maxEvaluations = 150
        , maxRestarts = 1
        , maxMoves = 12
        }


-- ============================================================
-- 2. CONTRATO PUBLICO DEL GENERADOR
-- ============================================================

generatorContractSuite :: Suite
generatorContractSuite =
    ( "Intelligent Generator: contrato y entradas"
    ,
        [ checkEqIO
            "rechaza cantidad negativa de casillas vacias"
            NoCandidateFound
            (generateIntelligentSudoku Easy (-1) testConfig)

        , checkEqIO
            "rechaza mas de 81 casillas vacias"
            NoCandidateFound
            (generateIntelligentSudoku Easy 82 testConfig)
        ]
    )


-- ============================================================
-- 3. INVARIANTES DE LOS TABLEROS GENERADOS
-- ============================================================

generatorValiditySuite :: Suite
generatorValiditySuite =
    ( "Intelligent Generator: validez y unicidad"
    ,
        [ generatorValidityTest Easy
        , generatorValidityTest Medium
        , generatorValidityTest Hard
        ]
    )


-- Genera un tablero y comprueba sus invariantes.
generatorValidityTest :: Difficulty -> Test
generatorValidityTest difficulty =
    checkRightIO
        (show difficulty ++ ": tablero valido y con solucion unica")
        (generateAndValidate difficulty)


generateAndValidate :: Difficulty -> IO (Either String ())
generateAndValidate difficulty = do

    result <-
        generateIntelligentSudoku
            difficulty
            40
            testConfig

    pure $
        case result of

            ExactDifficulty board _ ->
                validateGeneratedBoard board

            BestAvailable board _ ->
                validateGeneratedBoard board

            NoCandidateFound ->
                Left
                    ( "NoCandidateFound: no se obtuvo ningun tablero para "
                        ++ show difficulty
                    )


-- ============================================================
-- 4. COHERENCIA DE LA DIFICULTAD
-- ============================================================

generatorDifficultySuite :: Suite
generatorDifficultySuite =
    ( "Intelligent Generator: dificultad obtenida"
    ,
        [ generatorDifficultyTest Easy
        , generatorDifficultyTest Medium
        , generatorDifficultyTest Hard
        ]
    )


-- Comprueba que el resultado del generador sea coherente
-- con la dificultad que afirma haber encontrado.
generatorDifficultyTest :: Difficulty -> Test
generatorDifficultyTest difficulty =
    checkRightIO
        (show difficulty ++ ": resultado coherente con el perfil")
        (generateAndCheckDifficulty difficulty)


generateAndCheckDifficulty
    :: Difficulty
    -> IO (Either String ())
generateAndCheckDifficulty difficulty = do

    result <-
        generateIntelligentSudoku
            difficulty
            40
            testConfig

    pure $
        case result of

            ExactDifficulty board evaluation ->

                case validateGeneratedBoard board of

                    Left message ->
                        Left
                            ("ExactDifficulty: " ++ message)

                    Right () ->

                        if matchesDifficultyProfile
                            (difficultyProfile difficulty)
                            evaluation
                        then
                            Right ()
                        else
                            Left
                                ( "El generador devolvio ExactDifficulty, "
                                    ++ "pero la evaluacion no cumple el perfil "
                                    ++ show difficulty
                                )

            BestAvailable board evaluation ->

                case validateGeneratedBoard board of

                    Left message ->
                        Left
                            ("BestAvailable: " ++ message)

                    Right () ->

                        if matchesDifficultyProfile
                            (difficultyProfile difficulty)
                            evaluation
                        then
                            Left
                                ( "El generador devolvio BestAvailable, "
                                    ++ "pero la evaluacion ya cumple el perfil "
                                    ++ show difficulty
                                )
                        else
                            Right ()

            NoCandidateFound ->
                Left
                    ( "NoCandidateFound: no se encontro resultado para "
                        ++ show difficulty
                    )


-- ============================================================
-- 5. VALIDACION COMUN DE LOS TABLEROS
-- ============================================================

validateGeneratedBoard :: Board -> Either String ()

validateGeneratedBoard board

    | length board /= boardSize =
        Left
            ( "El tablero tiene "
                ++ show (length board)
                ++ " filas; se esperaban "
                ++ show boardSize
            )

    | any ((/= boardSize) . length) board =
        Left "Alguna fila no tiene exactamente 9 casillas."

    | not (isValidBoard board) =
        Left "El tablero viola las reglas del Sudoku."

    | solutions /= 1 =
        Left
            ( "El tablero no tiene solucion unica. "
                ++ "Cantidad de soluciones: "
                ++ show solutions
            )

    | otherwise =
        Right ()

    where
        solutions = countSolutions board
