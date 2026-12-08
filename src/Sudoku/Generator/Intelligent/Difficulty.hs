
module Sudoku.Generator.Intelligent.Difficulty
    ( DifficultyProfile(..)
    , difficultyProfile
    , allowedTechniques
    , matchesDifficultyProfile
    ,isTooHard
    ,objectiveFor
    ) where

import Sudoku.Logic.Types (Technique(..), LogicStep(..))
import Sudoku.Evaluation.Types
    ( Difficulty(..)
    , Evaluation(..)
    , LogicOutcome(..)
    )
import Sudoku.Evaluation.Classifier (difficultyLimit)

import Sudoku.Generator.Intelligent.Types (GenerationObjective(..))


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
    && evaluationDifficulty evaluation == Just(profileDifficulty profile)
    && all (`elem` permitted) techniquesUsed
    && any (`elem` required) techniquesUsed
    where
        permitted = allowedTechniques (profileDifficulty profile)
        techniquesUsed = map stepTechnique (evaluationSteps evaluation)
        required = profileRequiredAny profile

isTooHard :: DifficultyProfile -> Evaluation -> Bool
isTooHard profile evaluation =
    evaluationOutcome evaluation /= SolvedByLogic
        || any ((`notElem` permitted) . stepTechnique)
               (evaluationSteps evaluation)
  where
    permitted = allowedTechniques (profileDifficulty profile)

objectiveFor :: DifficultyProfile -> Evaluation -> GenerationObjective
objectiveFor profile evaluation
    | isTooHard profile evaluation = DecreaseDifficulty
    | otherwise                    = IncreaseDifficulty