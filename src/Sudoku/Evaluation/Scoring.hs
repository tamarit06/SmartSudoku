module Sudoku.Evaluation.Scoring
    ( techniqueScore
    , calculateScore
    ) where

import Sudoku.Logic.Types

-- Puntuacion asignada a cada tecnica.
techniqueScore :: Technique -> Int
techniqueScore NakedSingle      = 1
techniqueScore HiddenSingle     = 2
techniqueScore LockedCandidates = 3
techniqueScore NakedPair        = 4


-- Calcula D(P) = 10M + S + 2N.
calculateScore :: [LogicStep] -> Int
calculateScore [] = 0
calculateScore steps =
    10 * maxScore + totalScore + 2 * numberOfSteps
    where
        techniques = map stepTechnique steps

        -- Puntuacion de la tecnica mas avanzada.
        maxScore = maximum (map techniqueScore techniques)

        -- Suma de las puntuaciones de todas las tecnicas utilizadas.
        totalScore = sum (map techniqueScore techniques)

        -- Cantidad de pasos logicos.
        numberOfSteps = length steps