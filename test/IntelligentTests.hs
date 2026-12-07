module IntelligentTests
    ( intelligentSuites
    ) where

import Harness
import Fixtures
import Sudoku.Types
import Sudoku.Logic.Types
import Sudoku.Evaluation.Types
import Sudoku.Evaluation.Evaluator (evaluate)
import Sudoku.Evaluation.Scoring (calculateScore)
import Sudoku.Generator.Intelligent.Difficulty


intelligentSuites :: [Suite]
intelligentSuites =
    [ difficultyProfileSuite
    ]


-- Evaluacion artificial para probar cada condicion por separado.
evaluationWith :: Difficulty -> LogicOutcome -> [Technique] -> Evaluation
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