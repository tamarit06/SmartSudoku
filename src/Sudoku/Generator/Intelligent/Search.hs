
module Sudoku.Generator.Intelligent.Search
    ( search
    ) where

import Data.List (sortBy)
import Data.Maybe (isJust)

import Sudoku.Types (Board)

import Sudoku.Evaluation.Evaluator (evaluate)
import Sudoku.Evaluation.Types
    ( Evaluation(..)
    )

import Sudoku.Generator.Intelligent.Types
    ( Candidate(..)
    , CandidateRanking
    , ClueChange(..)
    , GenerationObjective(..)
    , GenerationResult(..)
    , SearchConfig(..)
    )

import Sudoku.Generator.Intelligent.Difficulty
    ( DifficultyProfile
    , matchesDifficultyProfile
    , objectiveFor
    )

import Sudoku.Generator.Intelligent.Opportunities
    ( analyzeOpportunities
    )

import Sudoku.Generator.Intelligent.Moves
    ( generateMoves
    , applyClueChange
    )

import Sudoku.Generator.Intelligent.Heuristic
    ( rankCandidate
    )


type RankedCandidate = (Candidate, Maybe CandidateRanking)

type SearchState =
    ( Int
    , [Board]
    , [RankedCandidate]
    , RankedCandidate
    )


-- | Inicia la búsqueda de un tablero que cumpla
-- exactamente el perfil de dificultad solicitado.
search
    :: Board
    -> Candidate
    -> GenerationObjective
    -> DifficultyProfile
    -> SearchConfig
    -> GenerationResult

search solution initial objective profile config
    | matchesDifficultyProfile profile initialEvaluation =
        ExactDifficulty initialBoard initialEvaluation

    | beamWidth config <= 0 =
        BestAvailable initialBoard initialEvaluation

    | maxDepth config <= 0 =
        BestAvailable initialBoard initialEvaluation

    | maxMoves config <= 0 =
        BestAvailable initialBoard initialEvaluation

    | otherwise =
        searchLevels
            solution
            objective
            profile
            config
            0
            initialFrontier
            initialState

  where
    initialBoard = candidateBoard initial
    initialEvaluation = candidateEvaluation initial

    initialAnalysis =
        analyzeOpportunities objective profile initialBoard

    initialRanking =
        rankCandidate objective profile initial initialAnalysis

    initialEntry = (initial, initialRanking)

    initialFrontier
        | isJust initialRanking = [initialEntry]
        | otherwise = []

    -- El candidato inicial ya fue evaluado por Intelligent.
    -- Por eso no consume maxEvaluations.
    initialState =
        ( 0
        , [initialBoard]
        , []
        , initialEntry
        )


-- | Controla los niveles de la búsqueda.
searchLevels
    :: Board
    -> GenerationObjective
    -> DifficultyProfile
    -> SearchConfig
    -> Int
    -> [RankedCandidate]
    -> SearchState
    -> GenerationResult

searchLevels solution objective profile config depth frontier state
    | null frontier =
        resultFromState state

    | depth >= maxDepth config =
        resultFromState state

    | evaluationsUsed >= maxEvaluations config =
        resultFromState state

    | otherwise =
        case expandFrontier
                solution
                objective
                profile
                config
                frontier
                state of

            Left result ->
                result

            Right expandedState ->
                let nextCandidates =
                        selectBestCandidates
                            (beamWidth config)
                            (nextFrontier expandedState)

                    nextState =
                        clearNextFrontier expandedState

                in
                    if null nextCandidates
                        then resultFromState nextState
                        else
                            searchLevels
                                solution
                                objective
                                profile
                                config
                                (depth + 1)
                                nextCandidates
                                nextState

  where
    evaluationsUsed = stateEvaluations state


-- | Expande todos los candidatos del nivel actual.
expandFrontier
    :: Board
    -> GenerationObjective
    -> DifficultyProfile
    -> SearchConfig
    -> [RankedCandidate]
    -> SearchState
    -> Either GenerationResult SearchState

expandFrontier solution objective profile config frontier state =
    expandParents frontier state

  where
    expandParents [] currentState =
        Right currentState

    expandParents ((parent, _):remaining) currentState
        | stateEvaluations currentState >= maxEvaluations config =
            Right currentState

        | otherwise =
            let parentBoard = candidateBoard parent

                -- El objetivo se recalcula para cada padre: un tablero
                -- que ya bajo a un nivel valido debe volver a subir.
                parentObjective =
                    objectiveFor profile (candidateEvaluation parent)

                analysis =
                    analyzeOpportunities
                        parentObjective
                        profile
                        parentBoard

                availableMoves =
                    generateMoves
                        parentObjective
                        solution
                        parent
                        analysis

                -- maxMoves limita los sucesores explorados
                -- para ESTE candidato padre.
                limitedMoves =
                    take
                        (max 0 (maxMoves config))
                        availableMoves

            in
                case expandMoves
                        solution
                        parentObjective
                        profile
                        config
                        parent
                        limitedMoves
                        currentState of

                    Left result ->
                        Left result

                    Right updatedState ->
                        expandParents remaining updatedState


-- | Aplica y evalúa los movimientos de un candidato padre.
expandMoves
    :: Board
    -> GenerationObjective
    -> DifficultyProfile
    -> SearchConfig
    -> Candidate
    -> [ClueChange]
    -> SearchState
    -> Either GenerationResult SearchState

expandMoves solution objective profile config parent moves state
    | null moves =
        Right state

    | stateEvaluations state >= maxEvaluations config =
        Right state

    | otherwise =
        let change = head moves
            remainingMoves = tail moves

            parentBoard = candidateBoard parent

        in
            case applyClueChange parentBoard change of

                Nothing ->
                    expandMoves
                        solution
                        objective
                        profile
                        config
                        parent
                        remainingMoves
                        state

                Just newBoard
                    | newBoard `elem` stateVisited state ->
                        expandMoves
                            solution
                            objective
                            profile
                            config
                            parent
                            remainingMoves
                            state

                    | otherwise ->
                        let evaluatedState =
                                incrementEvaluations
                                    (markVisited newBoard state)

                        in
                            case evaluate newBoard of

                                -- Un tablero sin solucion unica no cuenta
                                -- como evaluacion: solo se marca visitado.
                                Left _ ->
                                    expandMoves
                                        solution
                                        objective
                                        profile
                                        config
                                        parent
                                        remainingMoves
                                        (markVisited newBoard state)

                                Right evaluation ->
                                    let candidate =
                                            Candidate
                                                { candidateBoard = newBoard
                                                , candidateEvaluation = evaluation
                                                , candidateDepth =
                                                    candidateDepth parent + 1
                                                , candidateScore =
                                                    evaluationScore evaluation
                                                , candidateHistory =
                                                    candidateHistory parent
                                                        ++ [change]
                                                }

                                    in
                                        if matchesDifficultyProfile
                                                profile
                                                evaluation
                                            then
                                                Left
                                                    (ExactDifficulty
                                                        newBoard
                                                        evaluation
                                                    )

                                            else
                                                let childObjective =
                                                        objectiveFor
                                                            profile
                                                            evaluation

                                                    analysis =
                                                        analyzeOpportunities
                                                            childObjective
                                                            profile
                                                            newBoard

                                                    ranking =
                                                        rankCandidate
                                                            childObjective
                                                            profile
                                                            candidate
                                                            analysis

                                                    updatedState =
                                                        if shouldKeep ranking
                                                            then
                                                                addCandidate
                                                                    (candidate, ranking)
                                                                    evaluatedState
                                                            else
                                                                evaluatedState

                                                in
                                                    expandMoves
                                                        solution
                                                        objective
                                                        profile
                                                        config
                                                        parent
                                                        remainingMoves
                                                        updatedState


-- | Un candidato solo se conserva si tiene un ranking válido.
-- Los candidatos demasiado difíciles deben recibir TooHard
-- desde Heuristic cuando se está disminuyendo la dificultad.
shouldKeep :: Maybe CandidateRanking -> Bool
shouldKeep = isJust


-- | Selecciona los mejores candidatos para el siguiente nivel.
selectBestCandidates
    :: Int
    -> [RankedCandidate]
    -> [RankedCandidate]

selectBestCandidates limit =
    take (max 0 limit)
        . sortBy compareRanking

  where
    compareRanking (_, rankingA) (_, rankingB) =
        compare rankingB rankingA


-- | Construye el resultado cuando la búsqueda termina
-- sin encontrar una dificultad exacta.
resultFromState :: SearchState -> GenerationResult
resultFromState state =
    let (best, _) = stateBest state
    in
        BestAvailable
            (candidateBoard best)
            (candidateEvaluation best)


-- | Actualiza el mejor candidato encontrado.
addCandidate
    :: RankedCandidate
    -> SearchState
    -> SearchState

addCandidate entry state =
    let currentNext = nextFrontier state
        currentBest = stateBest state

        updatedBest =
            preferBest entry currentBest

    in
        setNextFrontier (entry : currentNext)
            (setBest updatedBest state)


-- | Compara dos candidatos usando sus rankings.
preferBest
    :: RankedCandidate
    -> RankedCandidate
    -> RankedCandidate

preferBest newEntry@(_, newRanking) oldEntry@(_, oldRanking) =
    case (newRanking, oldRanking) of

        (Just newScore, Just oldScore)
            | newScore > oldScore -> newEntry
            | otherwise -> oldEntry

        (Just _, Nothing) ->
            newEntry

        (Nothing, Just _) ->
            oldEntry

        (Nothing, Nothing) ->
            oldEntry


-- | Marca un tablero como visitado.
markVisited :: Board -> SearchState -> SearchState
markVisited board (evaluations, visited, next, best) =
    (evaluations, board : visited, next, best)


-- | Incrementa el número de evaluaciones realizadas.
incrementEvaluations :: SearchState -> SearchState
incrementEvaluations (evaluations, visited, next, best) =
    (evaluations + 1, visited, next, best)


-- | Limpia los candidatos del siguiente nivel.
clearNextFrontier :: SearchState -> SearchState
clearNextFrontier (evaluations, visited, _, best) =
    (evaluations, visited, [], best)


-- SearchState accessors

stateEvaluations :: SearchState -> Int
stateEvaluations (evaluations, _, _, _) = evaluations

stateVisited :: SearchState -> [Board]
stateVisited (_, visited, _, _) = visited

nextFrontier :: SearchState -> [RankedCandidate]
nextFrontier (_, _, next, _) = next

stateBest :: SearchState -> RankedCandidate
stateBest (_, _, _, best) = best


-- SearchState updates

setNextFrontier
    :: [RankedCandidate]
    -> SearchState
    -> SearchState

setNextFrontier next (evaluations, visited, _, best) =
    (evaluations, visited, next, best)


setBest
    :: RankedCandidate
    -> SearchState
    -> SearchState

setBest best (evaluations, visited, next, _) =
    (evaluations, visited, next, best)
