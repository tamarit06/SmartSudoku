
module Sudoku.Generator.Intelligent.Intelligent
    ( generateIntelligentSudoku
    ) where

import Sudoku.Types
    ( Board
    , Position
    , boardSize
    )

import Sudoku.Random (shuffleList)

import Sudoku.Generator.Complete
    ( generateCompleteSudoku
    )

import Sudoku.Generator.Removal
    ( removeCells
    )

import Sudoku.Generator.Intelligent.Types
    ( Candidate(..)
    , SearchConfig(..)
    , GenerationResult(..)
    , GenerationObjective(..)
    )

import Sudoku.Generator.Intelligent.Difficulty
    ( DifficultyProfile
    , difficultyProfile
    , matchesDifficultyProfile
    )

import Sudoku.Generator.Intelligent.Search
    ( search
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
-- eliminar inicialmente, conservando siempre la solucion unica.
--
-- maxRestarts controla cuantos nuevos tableros completos
-- se pueden generar si una busqueda no encuentra la dificultad.
generateIntelligentSudoku
    :: Difficulty
    -> Int
    -> SearchConfig
    -> IO GenerationResult

generateIntelligentSudoku difficulty initialEmptyCells config

    -- El generador inteligente solo trabaja hasta Hard.
    | difficulty `notElem` [Easy, Medium, Hard] =
        pure NoCandidateFound

    -- La cantidad inicial de casillas vacias debe ser valida.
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
-- CICLO DE REINICIOS
-- ============================================================

-- Cada intento genera un tablero completo diferente.
--
-- Se conserva el mejor resultado encontrado entre los intentos.
-- Si aparece una solucion exacta, se devuelve inmediatamente.
generateAttempts
    :: DifficultyProfile
    -> Int
    -> SearchConfig
    -> Int
    -> Maybe (GenerationResult, Maybe CandidateRanking)
    -> IO GenerationResult

generateAttempts profile initialEmptyCells config
    remainingRestarts bestResultSoFar = do

        completeResult <- generateCompleteSudoku

        case completeResult of

            -- No se pudo generar un tablero completo.
            Nothing ->
                retry

            Just solution -> do

                initialBoard <-
                    createInitialBoard
                        solution
                        initialEmptyCells

                case evaluate initialBoard of

                    -- No se pudo evaluar el tablero inicial.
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
-- PREPARACION DEL TABLERO INICIAL
-- ============================================================

-- Elimina pistas de una solucion completa.
--
-- Las posiciones se mezclan aleatoriamente para evitar que
-- todos los intentos comiencen eliminando las mismas casillas.
createInitialBoard
    :: Board
    -> Int
    -> IO Board

createInitialBoard solution targetEmptyCells = do

    shuffledPositions <-
        shuffleList allPositions

    pure $
        removeCells
            solution
            shuffledPositions
            targetEmptyCells

    where
        allPositions =
            [ (row, col)
            | row <- [0 .. boardSize - 1]
            , col <- [0 .. boardSize - 1]
            ]


-- ============================================================
-- ELECCION DE LA DIRECCION DE BUSQUEDA
-- ============================================================

processInitialCandidate
    :: Board
    -> Candidate
    -> DifficultyProfile
    -> SearchConfig
    -> Int
    -> Maybe (GenerationResult, Maybe CandidateRanking)
    -> IO GenerationResult

processInitialCandidate
    solution
    initialCandidate
    profile
    config
    remainingRestarts
    bestResultSoFar =

    let evaluation =
            candidateEvaluation initialCandidate

    in
        -- Si el tablero inicial ya cumple el perfil,
        -- no necesitamos iniciar Beam Search.
        if matchesDifficultyProfile profile evaluation
            then
                pure $
                    ExactDifficulty
                        (candidateBoard initialCandidate)
                        evaluation

            else
                case compare
                    (evaluationDifficulty evaluation)
                    (profileDifficulty profile)
                of

                    -- El tablero es mas facil que el objetivo.
                    -- Debemos eliminar pistas estrategicamente.
                    LT ->
                        runSearch
                            solution
                            initialCandidate
                            IncreaseDifficulty
                            profile
                            config
                            remainingRestarts
                            bestResultSoFar

                    -- El tablero es mas dificil que el objetivo.
                    -- Debemos restaurar pistas estrategicamente.
                    GT ->
                        runSearch
                            solution
                            initialCandidate
                            DecreaseDifficulty
                            profile
                            config
                            remainingRestarts
                            bestResultSoFar

                    -- Tiene la misma etiqueta de dificultad,
                    -- pero no cumple el perfil solicitado.
                    --
                    -- No elegimos una direccion arbitraria:
                    -- iniciamos otro intento con una solucion nueva.
                    EQ ->
                        retryAttempt
                            profile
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
    -> SearchConfig
    -> Int
    -> Maybe (GenerationResult, Maybe CandidateRanking)
    -> IO GenerationResult

runSearch
    solution
    initialCandidate
    objective
    profile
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

        -- La primera solucion exacta termina toda la generacion.
        exact@(ExactDifficulty _ _) ->
            pure exact

        -- Search encontro un candidato valido, pero no exacto.
        -- Lo comparamos con el mejor resultado de intentos anteriores.
        available@(BestAvailable _ _) ->

            let updatedBest =
                    chooseBestResult
                        profile
                        objective
                        available
                        bestResultSoFar

            in
                retryAttempt
                    profile
                    config
                    remainingRestarts
                    updatedBest

        -- Esta busqueda no encontro candidatos utilizables.
        NoCandidateFound ->
            retryAttempt
                profile
                config
                remainingRestarts
                bestResultSoFar


-- ============================================================
-- COMPARACION ENTRE REINICIOS
-- ============================================================

-- Calcula el ranking de un resultado para poder compararlo
-- con los mejores candidatos de intentos anteriores.
chooseBestResult
    :: DifficultyProfile
    -> GenerationObjective
    -> GenerationResult
    -> Maybe (GenerationResult, Maybe CandidateRanking)
    -> Maybe (GenerationResult, Maybe CandidateRanking)

chooseBestResult profile objective newResult oldBest =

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

                analysis =
                    analyzeOpportunities
                        objective
                        profile
                        board

                ranking =
                    rankCandidate
                        profile
                        candidate
                        analysis

                newEntry =
                    (newResult, ranking)

            in
                case oldBest of
                    Nothing ->
                        Just newEntry

                    Just (_, oldRanking)
                        | ranking > oldRanking ->
                            Just newEntry

                        | otherwise ->
                            oldBest

        _ ->
            oldBest


-- ============================================================
-- REINICIO
-- ============================================================

retryAttempt
    :: DifficultyProfile
    -> SearchConfig
    -> Int
    -> Maybe (GenerationResult, Maybe CandidateRanking)
    -> IO GenerationResult

retryAttempt profile config remainingRestarts bestResultSoFar
    | remainingRestarts <= 0 =
        pure (finalResult bestResultSoFar)

    | otherwise = do
        -- Se genera un tablero completo nuevo.
        --
        -- generateAttempts vuelve a preparar el tablero inicial
        -- y selecciona nuevamente la direccion de busqueda.
        generateAttempts
            profile
            initialEmptyCells
            config
            (remainingRestarts - 1)
            bestResultSoFar

    where
        -- Este valor debe ser el mismo objetivo de vacias
        -- utilizado durante los intentos anteriores.
        initialEmptyCells = 0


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
