
module Sudoku.Generator.Intelligent.Intelligent
    ( generateIntelligentSudoku
    ) where

import Sudoku.Types
    ( Board
    , boardSize
    )

import Sudoku.Generator
    ( generateSudokuWithSolution
    )

import Sudoku.Generator.Intelligent.Types
    ( Candidate(..)
    , CandidateRanking
    , SearchConfig(..)
    , GenerationResult(..)
    ,GenerationObjective(..)
    )

import Sudoku.Generator.Intelligent.Difficulty
    ( DifficultyProfile
    , difficultyProfile
    , matchesDifficultyProfile
    , objectiveFor
    )

import Sudoku.Generator.Intelligent.Search
    ( search
    )

import Sudoku.Generator.Intelligent.Opportunities
    ( analyzeOpportunities
    )

import Sudoku.Generator.Intelligent.Heuristic
    ( rankCandidate
    )

import Sudoku.Evaluation.Evaluator
    ( evaluate
    )

import Sudoku.Evaluation.Types
    ( Difficulty(..)
    , Evaluation(..)
    )


-- ============================================================
-- GENERACION INTELIGENTE
-- ============================================================

-- Genera un Sudoku de dificultad Easy, Medium o Hard.
--
-- initialEmptyCells determina cuantas casillas se intentan
-- eliminar inicialmente, conservando la solucion unica.
--
-- maxRestarts controla cuantos intentos adicionales se
-- realizan si una busqueda no encuentra la dificultad.

generateIntelligentSudoku
    :: Difficulty
    -> SearchConfig
    -> IO GenerationResult
generateIntelligentSudoku difficulty config
    | difficulty `notElem` [Easy, Medium, Hard] =
        pure NoCandidateFound

    | otherwise =
        generateIntelligentSudokuWithEmptyCells
            difficulty
            (initialEmptyCellsFor difficulty)
            config


initialEmptyCellsFor :: Difficulty -> Int
initialEmptyCellsFor Easy   = 45
initialEmptyCellsFor Medium = 53
initialEmptyCellsFor Hard   = 56


generateIntelligentSudokuWithEmptyCells
    :: Difficulty
    -> Int
    -> SearchConfig
    -> IO GenerationResult
generateIntelligentSudokuWithEmptyCells difficulty initialEmptyCells config
    | initialEmptyCells < 0
        || initialEmptyCells > boardSize * boardSize =
        pure NoCandidateFound

    | otherwise =
        generateAttempts
            profile
            initialEmptyCells
            config
            (max 0 (maxRestarts config))
            Nothing

  where
    profile = difficultyProfile difficulty



-- ============================================================
-- CICLO DE INTENTOS
-- ============================================================

-- Cada intento genera una solucion completa nueva y
-- un tablero inicial con las pistas eliminadas.
--
-- Si la busqueda no encuentra una dificultad exacta,
-- se conserva el mejor resultado y se intenta nuevamente.
generateAttempts
    :: DifficultyProfile
    -> Int
    -> SearchConfig
    -> Int
    -> Maybe (GenerationResult, Maybe CandidateRanking)
    -> IO GenerationResult

generateAttempts profile initialEmptyCells config
    remainingRestarts bestResultSoFar = do

    generatedResult <-
        generateSudokuWithSolution initialEmptyCells

    case generatedResult of

        Nothing ->
            retry

        Just (solution, initialBoard) ->

            case evaluate initialBoard of

                Left _ ->
                    retry

                Right evaluation ->

                    let initialCandidate =
                            Candidate
                                { candidateBoard = initialBoard
                                , candidateEvaluation = evaluation
                                , candidateDepth = 0
                                , candidateScore =
                                    evaluationScore evaluation
                                , candidateHistory = []
                                }

                    in
                        processInitialCandidate
                            solution
                            initialCandidate
                            profile
                            initialEmptyCells
                            config
                            remainingRestarts
                            bestResultSoFar

  where
    retry
        | remainingRestarts <= 0 =
            pure (finalResult bestResultSoFar)

        | otherwise =
            generateAttempts
                profile
                initialEmptyCells
                config
                (remainingRestarts - 1)
                bestResultSoFar


-- ============================================================
-- ELECCION DE LA DIRECCION DE BUSQUEDA
-- ============================================================

processInitialCandidate
    :: Board
    -> Candidate
    -> DifficultyProfile
    -> Int
    -> SearchConfig
    -> Int
    -> Maybe (GenerationResult, Maybe CandidateRanking)
    -> IO GenerationResult

processInitialCandidate
    solution
    initialCandidate
    profile
    initialEmptyCells
    config
    remainingRestarts
    bestResultSoFar =

    let evaluation =
            candidateEvaluation initialCandidate

    in
        if matchesDifficultyProfile profile evaluation
            then
                pure $
                    ExactDifficulty
                        (candidateBoard initialCandidate)
                        evaluation

            else
                runSearch
                    solution
                    initialCandidate
                    (objectiveFor profile evaluation)
                    profile
                    initialEmptyCells
                    config
                    remainingRestarts
                    bestResultSoFar


-- ============================================================
-- EJECUCION DE BEAM SEARCH
-- ============================================================

runSearch
    :: Board
    -> Candidate
    -> GenerationObjective
    -> DifficultyProfile
    -> Int
    -> SearchConfig
    -> Int
    -> Maybe (GenerationResult, Maybe CandidateRanking)
    -> IO GenerationResult

runSearch
    solution
    initialCandidate
    objective
    profile
    initialEmptyCells
    config
    remainingRestarts
    bestResultSoFar =

    case search
        solution
        initialCandidate
        objective
        profile
        config
    of

        ExactDifficulty board evaluation ->
            pure (ExactDifficulty board evaluation)

        available@(BestAvailable _ _) ->

            let updatedBest =
                    chooseBestResult
                        profile
                        available
                        bestResultSoFar

            in
                retryAttempt
                    profile
                    initialEmptyCells
                    config
                    remainingRestarts
                    updatedBest

        NoCandidateFound ->
            retryAttempt
                profile
                initialEmptyCells
                config
                remainingRestarts
                bestResultSoFar


-- ============================================================
-- COMPARACION ENTRE INTENTOS
-- ============================================================

-- Calcula el ranking del resultado de esta busqueda
-- y lo compara con el mejor resultado anterior.
chooseBestResult
    :: DifficultyProfile
    -> GenerationResult
    -> Maybe (GenerationResult, Maybe CandidateRanking)
    -> Maybe (GenerationResult, Maybe CandidateRanking)

chooseBestResult profile newResult oldBest =

    case newResult of

        BestAvailable board evaluation ->

            let candidate =
                    Candidate
                        { candidateBoard = board
                        , candidateEvaluation = evaluation
                        , candidateDepth = 0
                        , candidateScore = evaluationScore evaluation
                        , candidateHistory = []
                        }

                candidateObjective =
                    objectiveFor profile evaluation

                analysis =
                    analyzeOpportunities
                        candidateObjective
                        profile
                        board

                ranking =
                    rankCandidate
                        candidateObjective
                        profile
                        candidate
                        analysis

                newEntry =
                    (newResult, ranking)

            in
                case oldBest of

                    Nothing ->
                        Just newEntry

                    Just (_, oldRanking) ->
                        if isBetterRanking ranking oldRanking
                            then Just newEntry
                            else oldBest

        _ ->
            oldBest


-- Un resultado solo reemplaza al anterior si tiene
-- un ranking mejor.
isBetterRanking
    :: Maybe CandidateRanking
    -> Maybe CandidateRanking
    -> Bool

isBetterRanking (Just newRanking) (Just oldRanking) =
    newRanking > oldRanking

isBetterRanking (Just _) Nothing =
    True

isBetterRanking Nothing _ =
    False


-- ============================================================
-- REINICIO
-- ============================================================

retryAttempt
    :: DifficultyProfile
    -> Int
    -> SearchConfig
    -> Int
    -> Maybe (GenerationResult, Maybe CandidateRanking)
    -> IO GenerationResult

retryAttempt
    profile
    initialEmptyCells
    config
    remainingRestarts
    bestResultSoFar

    | remainingRestarts <= 0 =
        pure (finalResult bestResultSoFar)

    | otherwise =
        generateAttempts
            profile
            initialEmptyCells
            config
            (remainingRestarts - 1)
            bestResultSoFar


-- ============================================================
-- RESULTADO FINAL
-- ============================================================

finalResult
    :: Maybe (GenerationResult, Maybe CandidateRanking)
    -> GenerationResult

finalResult Nothing =
    NoCandidateFound

finalResult (Just (result, _)) =
    result
