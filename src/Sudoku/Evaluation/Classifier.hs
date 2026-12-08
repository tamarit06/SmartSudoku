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



-- Tecnica mas avanzada usada en una lista de pasos.
hardestTechnique :: [LogicStep] -> Maybe Technique
hardestTechnique [] = Nothing
hardestTechnique steps = Just (maximum (map stepTechnique steps))


-- Clasifica una ejecucion logica.
classify :: LogicRun -> Maybe Difficulty
classify run =
    case runOutcome run of
        SolvedByLogic ->
            Just (maybe Easy techniqueDifficulty
                        (hardestTechnique (runSteps run)))
        _ -> Nothing