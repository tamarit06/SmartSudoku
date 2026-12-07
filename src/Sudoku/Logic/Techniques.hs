module Sudoku.Logic.Techniques
    ( techniqueLevel
    , findNextStep
    , findNextStepUpTo
    ) where

import Sudoku.Logic.Types
import Sudoku.Logic.Techniques.NakedSingle (findNakedSingle)
import Sudoku.Logic.Techniques.HiddenSingle (findHiddenSingle)
import Sudoku.Logic.Techniques.LockedCandidates (findLockedCandidates)
import Sudoku.Logic.Techniques.NakedPair (findNakedPair)


-- Cada tecnica con su buscador, de la mas facil a la mas dificil.
-- El orden de esta lista debe coincidir con el de Technique.
techniqueFinders :: [(Technique, CandidateState -> Maybe LogicStep)]
techniqueFinders =
    [ (NakedSingle, findNakedSingle)
    , (HiddenSingle, findHiddenSingle)
    , (LockedCandidates, findLockedCandidates)
    , (NakedPair, findNakedPair)
    ]


-- Nivel de dificultad de una tecnica (1 = la mas facil).
techniqueLevel :: Technique -> Int
techniqueLevel technique =
    fromEnum technique + 1


-- Siguiente paso usando cualquier tecnica, probando de la mas facil
-- a la mas dificil.
findNextStep :: SolverState -> Maybe LogicStep
findNextStep =
    findNextStepUpTo maxBound


-- Siguiente paso usando solo tecnicas hasta un nivel maximo.
-- Servira al generador para limitar la dificultad de un puzzle.
findNextStepUpTo :: Technique -> SolverState -> Maybe LogicStep
findNextStepUpTo maxTechnique state =
    case
        [ step
        | (technique, finder) <- techniqueFinders
        , technique <= maxTechnique
        , Just step <- [finder (stateCandidates state)]
        ] of

        (step : _) -> Just step
        [] -> Nothing