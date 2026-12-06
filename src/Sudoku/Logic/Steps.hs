module Sudoku.Logic.Steps
    ( initializeSolverState
    , applyStep
    ) where

import Sudoku.Types
import Sudoku.Board (applyMove)
import Sudoku.Logic.CandidateState
import Sudoku.Logic.Types


-- Construye el estado inicial a partir de un tablero.
initializeSolverState :: Board -> SolverState
initializeSolverState board =
    SolverState
        { stateBoard = board
        , stateCandidates = initializeCandidateState board
        }


-- Aplica un paso al estado. Es la unica via para modificarlo.
-- Devuelve Nothing si el paso no es aplicable o no cambia nada
-- (asi un buscador defectuoso nunca provoca un bucle infinito).
applyStep :: LogicStep -> SolverState -> Maybe SolverState
applyStep step state =
    case stepEffect step of

        Placement move -> do
            newBoard <- applyMove (stateBoard state) move
            Just SolverState
                { stateBoard = newBoard
                , stateCandidates =
                    updateCandidateStateAfterMove move (stateCandidates state)
                }

        Elimination eliminations ->
            let newCandidates =
                    foldl removeOne (stateCandidates state) eliminations
            in
                if newCandidates == stateCandidates state
                    then Nothing
                    else Just state { stateCandidates = newCandidates }
    where
        removeOne candidates (position, number) =
            removeCandidate position number candidates