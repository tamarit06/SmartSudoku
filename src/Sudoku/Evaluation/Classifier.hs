module Sudoku.Evaluation.Classifier
    ( classify
    , techniqueDifficulty
    , difficultyLimit
    , hardestTechnique
    ) where

import Sudoku.Evaluation.Types
import Sudoku.Logic.Types


-- Dificultad que implica necesitar una tecnica.
techniqueDifficulty :: Technique -> Difficulty
techniqueDifficulty NakedSingle      = Easy
techniqueDifficulty HiddenSingle     = Easy
techniqueDifficulty LockedCandidates = Medium
techniqueDifficulty NakedPair        = Hard


-- Tecnica mas avanzada que permite un nivel (la usa el generador).
difficultyLimit :: Difficulty -> Technique
difficultyLimit Easy   = HiddenSingle
difficultyLimit Medium = LockedCandidates
difficultyLimit Hard   = NakedPair
difficultyLimit Expert = maxBound


-- Tecnica mas avanzada usada en una lista de pasos.
hardestTechnique :: [LogicStep] -> Maybe Technique
hardestTechnique [] = Nothing
hardestTechnique steps = Just (maximum (map stepTechnique steps))


-- Clasifica una ejecucion logica.
-- Si no se resuelve del todo con las tecnicas disponibles, es Experto.
classify :: LogicRun -> Difficulty
classify run =
    case runOutcome run of
        SolvedByLogic ->
            maybe Easy techniqueDifficulty (hardestTechnique (runSteps run))

        _ ->
            Expert