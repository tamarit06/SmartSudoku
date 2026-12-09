
module Sudoku.Generator.Intelligent.Heuristic
    ( rankCandidate
    , isOverDifficulty
    , logicalProgress
    ) where

import Sudoku.Types
import Sudoku.Logic.Types
    ( LogicStep(..)
    , StepEffect(..)
    , stepTechnique
    )
import Sudoku.Evaluation.Types
    ( Evaluation(..)
    , Difficulty(..)
    , LogicOutcome(..)
    , LogicRun(..)
    )
import Sudoku.Evaluation.LogicSolver (solveLogically)
import Sudoku.Generator.Intelligent.Types
    ( Candidate(..)
    , CandidateRanking(..)
    , OpportunityAnalysis(..)
    , StructuralPotential(..)
    , GenerationObjective(..)
    )
import Sudoku.Generator.Intelligent.Difficulty
    ( DifficultyProfile(..)
    , allowedTechniques
    , matchesDifficultyProfile
    , isTooHard
    )
import Sudoku.Generator.Intelligent.Opportunities


-- ============================================================
-- COMPATIBILIDAD
-- ============================================================

-- Comprueba si una evaluacion utiliza tecnicas superiores
-- a las permitidas por el perfil solicitado.
isOverDifficulty :: DifficultyProfile -> Evaluation -> Bool

isOverDifficulty profile evaluation =
    evaluationOutcome evaluation == SolvedByLogic
        && any exceedsLimit techniquesUsed
    where
        permitted =
            allowedTechniques (profileDifficulty profile)

        techniquesUsed =
            map stepTechnique (evaluationSteps evaluation)

        exceedsLimit technique =
            technique `notElem` permitted


-- ============================================================
-- RANKING DE CANDIDATOS
-- ============================================================

-- Clasifica y puntua un candidato segun el objetivo
-- actual de la generacion.
--
-- Nothing significa que el candidato debe descartarse.

rankCandidate
    :: GenerationObjective
    -> DifficultyProfile
    -> Candidate
    -> OpportunityAnalysis
    -> Maybe CandidateRanking

rankCandidate objective profile candidate analysis
    | evaluationOutcome evaluation == Contradiction =
        Nothing

    | objective == IncreaseDifficulty && tooHard =
        Nothing

    | objective == DecreaseDifficulty && tooHard =
        Just (TooHard
            (negate forbiddenSteps)
            progress
        )

    | otherwise =
        Just (OnTrack
            pressure
            proximity
            potentialCount
            progress
            (evaluationScore evaluation)
            emptyCells
        )

    where
        evaluation = candidateEvaluation candidate

        progress = logicalProgress candidate

        -- Gradiente real hacia una dificultad mayor.
        pressure =
            case objective of
                IncreaseDifficulty ->
                    hardnessPressure profile (candidateBoard candidate)

                DecreaseDifficulty ->
                    negate (hardnessPressure profile (candidateBoard candidate))

        emptyCells = countEmptyCells (candidateBoard candidate)

        permitted = allowedTechniques (profileDifficulty profile)

        tooHard = isTooHard profile evaluation

        forbiddenSteps =
            length
                [ ()
                | step <- evaluationSteps evaluation
                , stepTechnique step `notElem` permitted
                ]

        proximity =
            techniqueProximity
                objective profile evaluation analysis

        potentialCount =
            case objective of
                IncreaseDifficulty ->
                    structuralPotentialCount
                        profile analysis

                DecreaseDifficulty ->
                    negate (length (structuralPotentials analysis))

-- ============================================================
-- PRESION DE DIFICULTAD
-- ============================================================

-- Mide cuanto depende el tablero de tecnicas avanzadas.
--
-- Para cada tecnica permitida por el perfil se resuelve el tablero
-- usando SOLO tecnicas hasta ese limite y se cuentan las casillas
-- que quedan vacias al atascarse (0 si se resuelve del todo).
--
-- Un tablero Easy con muchas pistas se resuelve incluso con
-- NakedSingle (presion 0). Al quitar pistas, NakedSingle empieza a
-- atascarse (la presion sube) mucho antes de que HiddenSingle falle,
-- asi que hay una pendiente que seguir hacia Medium y Hard.
hardnessPressure :: DifficultyProfile -> Board -> Int
hardnessPressure profile board =
    sum
        [ stuckCells (solveLogically limit board)
        | limit <- allowedTechniques (profileDifficulty profile)
        ]
  where
    stuckCells run =
        case runOutcome run of
            Stuck remaining -> remaining
            _               -> 0


-- ============================================================
-- PROXIMIDAD A LA DIFICULTAD
-- ============================================================

-- Mide la cercania del candidato a utilizar alguna
-- de las tecnicas requeridas por el perfil.
--
-- 3: ya utilizo una tecnica requerida.
-- 2: existe una oportunidad real de aplicarla.
-- 1: existe un potencial estructural para crearla.
-- 0: no existe ninguna de las anteriores.

techniqueProximity
    :: GenerationObjective
    -> DifficultyProfile
    -> Evaluation
    -> OpportunityAnalysis
    -> Int

techniqueProximity objective profile evaluation analysis
    | any (`elem` required) techniquesUsed = 3

    | any isRequiredOpportunity actual = 2

    | objective == IncreaseDifficulty
        && any isRequiredPotential potentials = 1

    | otherwise = 0

    where
        required = profileRequiredAny profile

        techniquesUsed =
            map stepTechnique (evaluationSteps evaluation)

        actual = actualOpportunities analysis

        potentials = structuralPotentials analysis

        isRequiredOpportunity step =
            stepTechnique step `elem` required

        isRequiredPotential potential =
            potentialTechnique potential `elem` required


-- ============================================================
-- POTENCIALES ESTRUCTURALES
-- ============================================================

-- Cuenta los potenciales relacionados con las tecnicas
-- requeridas por el perfil.

structuralPotentialCount
    :: DifficultyProfile
    -> OpportunityAnalysis
    -> Int

structuralPotentialCount profile analysis =
    length
        [ potential
        | potential <- structuralPotentials analysis
        , potentialTechnique potential `elem` profileRequiredAny profile
        ]


-- ============================================================
-- PROGRESO LOGICO
-- ============================================================

-- Calcula el porcentaje de casillas vacias que el
-- solucionador ha conseguido completar logicamente.

logicalProgress :: Candidate -> Int

logicalProgress candidate
    | initialEmptyCells == 0 = 100

    | otherwise =
        min 100
            (placements * 100 `div` initialEmptyCells)

    where
        initialEmptyCells =
            countEmptyCells (candidateBoard candidate)

        placements =
            length
                [ ()
                | step <- evaluationSteps
                    (candidateEvaluation candidate)
                , Placement _ <- [stepEffect step]
                ]


-- ============================================================
-- UTILIDADES
-- ============================================================

-- Cuenta las casillas vacias de un tablero.

countEmptyCells :: Board -> Int

countEmptyCells board =
    length
        [ ()
        | row <- board
        , cell <- row
        , cell == Nothing
        ]
