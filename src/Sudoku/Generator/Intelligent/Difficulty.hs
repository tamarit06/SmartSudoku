
module Sudoku.Generator.Intelligent.Difficulty
    ( DifficultyProfile(..)
    , difficultyProfile
    , allowedTechniques
    , matchesDifficultyProfile
    ) where

import Sudoku.Logic.Types (Technique(..), LogicStep(..))
import Sudoku.Evaluation.Types
    ( Difficulty(..)
    , Evaluation(..)
    , LogicOutcome(..)
    )
import Sudoku.Evaluation.Classifier (difficultyLimit)


-- Condiciones logicas que debe cumplir una dificultad.
data DifficultyProfile = DifficultyProfile
    { profileDifficulty :: Difficulty
    , profileRequiredAny :: [Technique]
    } deriving (Eq, Show)


-- Perfil de cada dificultad.
difficultyProfile :: Difficulty -> DifficultyProfile
difficultyProfile Easy =
    DifficultyProfile Easy [NakedSingle, HiddenSingle]

difficultyProfile Medium =
    DifficultyProfile Medium [LockedCandidates]

difficultyProfile Hard =
    DifficultyProfile Hard [NakedPair]


-- Tecnicas permitidas para cada dificultad.
allowedTechniques :: Difficulty -> [Technique]
allowedTechniques difficulty =
    filter (<= difficultyLimit difficulty) [minBound .. maxBound]


-- Comprueba si una evaluacion cumple el perfil solicitado.
matchesDifficultyProfile :: DifficultyProfile -> Evaluation -> Bool
matchesDifficultyProfile profile evaluation =
    evaluationOutcome evaluation == SolvedByLogic
    && evaluationDifficulty evaluation == profileDifficulty profile
    && all (`elem` permitted) techniquesUsed
    && any (`elem` required) techniquesUsed
    where
        permitted = allowedTechniques (profileDifficulty profile)
        techniquesUsed = map stepTechnique (evaluationSteps evaluation)
        required = profileRequiredAny profile
