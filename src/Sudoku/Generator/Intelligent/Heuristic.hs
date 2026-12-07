
module Sudoku.Generator.Intelligent.Heuristic
    ( rankCandidate
    , isOverDifficulty
    , logicalProgress
    ) where



import Sudoku.Types
import Sudoku.Logic.Types
    ( Technique
    , LogicStep(..)
    , StepEffect(..)
    )
import Sudoku.Evaluation.Types
    ( Evaluation(..)
    , Difficulty(..)
    , LogicOutcome(..)
    )
import Sudoku.Generator.Intelligent.Types
    ( Candidate(..)
    , CandidateRanking(..)
    , OpportunityAnalysis(..)
    , StructuralPotential(..)
    )
import Sudoku.Generator.Intelligent.Difficulty
import Sudoku.Generator.Intelligent.Opportunities


-- ============================================================
-- COMPATIBILIDAD
-- ============================================================

-- Comprueba si un candidato ya ha superado la dificultad solicitada.
isOverDifficulty :: DifficultyProfile -> Evaluation -> Bool
isOverDifficulty profile evaluation =
    evaluationOutcome evaluation == SolvedByLogic
        && any exceedsLimit techniquesUsed
    where
        permitted = allowedTechniques (profileDifficulty profile)

        techniquesUsed =
            map stepTechnique (evaluationSteps evaluation)

        exceedsLimit technique =
            technique `notElem` permitted


-- ============================================================
-- RANKING DE CANDIDATOS
-- ============================================================

-- Calcula el ranking de un candidato.
-- Nothing significa que no debe continuar en la busqueda.
rankCandidate
    :: DifficultyProfile
    -> Candidate
    -> OpportunityAnalysis
    -> Maybe CandidateRanking

rankCandidate profile candidate analysis
    | isOverDifficulty profile evaluation =
        Nothing

    | evaluationOutcome evaluation == Contradiction =
        Nothing

    | matchesDifficultyProfile profile evaluation =
        Just ExactRanking
            { rankingEmptyCells = countEmptyCells board
            , rankingEvaluatorScore = evaluationScore evaluation
            }

    | otherwise =
        Just ExploratoryRanking
            { rankingProximity =
                techniqueProximity profile evaluation analysis

            , rankingStructural =
                structuralPotentialCount profile analysis

            , rankingLogicalProgress =
                logicalProgress candidate

            , rankingEvaluatorScore =
                evaluationScore evaluation

            , rankingEmptyCells =
                countEmptyCells board
            }
    where
        evaluation = candidateEvaluation candidate
        board = candidateBoard candidate


-- ============================================================
-- PROXIMIDAD A LA DIFICULTAD
-- ============================================================

-- Mide que tan cerca esta el candidato de utilizar la tecnica
-- caracteristica de la dificultad solicitada.
--
-- 3: ya utilizo una tecnica requerida.
-- 2: tiene una oportunidad real de utilizarla.
-- 1: tiene un potencial estructural.
-- 0: todavia no presenta ninguna de las anteriores.
techniqueProximity
    :: DifficultyProfile
    -> Evaluation
    -> OpportunityAnalysis
    -> Int

techniqueProximity profile evaluation analysis
    | any (`elem` required) techniquesUsed = 3

    | any isRequiredOpportunity actual = 2

    | any isRequiredPotential potentials = 1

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


-- Cuenta los potenciales estructurales relacionados con la dificultad.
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

-- Calcula el porcentaje de casillas vacias que el solucionador
-- ha conseguido completar mediante tecnicas logicas.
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
                | step <- evaluationSteps (candidateEvaluation candidate)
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
