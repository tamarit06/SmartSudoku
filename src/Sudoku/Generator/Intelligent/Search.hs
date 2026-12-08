module Sudoku.Generator.Intelligent.Search
    ( search
    ) where

import Data.List (sortBy)
import Data.Maybe (isJust)

import Sudoku.Types (Board)

import Sudoku.Evaluation.Evaluator (evaluate)
import Sudoku.Evaluation.Types
    ( Evaluation(..)
    , EvaluationError
    )

import Sudoku.Generator.Intelligent.Types
    ( Candidate(..)
    , CandidateRanking
    , GenerationObjective(..)
    , GenerationResult(..)
    , SearchConfig(..)
    )

import Sudoku.Generator.Intelligent.Difficulty
    ( DifficultyProfile
    , matchesDifficultyProfile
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
    , isOverDifficulty
    )


-- Un candidato junto con su ranking heuristico.
type RankedCandidate = (Candidate, Maybe CandidateRanking)


-- Estado acumulado durante una busqueda.
--
-- evaluationsUsed:
--     cantidad de evaluaciones realizadas por Search.
--
-- visitedBoards:
--     tableros que ya fueron procesados, incluso si no
--     pudieron evaluarse correctamente.
--
-- nextFrontier:
--     candidatos generados para la siguiente iteracion.
--
-- bestCandidate:
--     mejor candidato encontrado hasta el momento.
type SearchState =
    ( Int
    , [Board]
    , [RankedCandidate]
    , RankedCandidate
    )


-- Busca un tablero que cumpla exactamente el perfil solicitado.
--
-- La solucion completa se utiliza para restaurar pistas.
-- El candidato inicial ya debe contener una evaluacion valida.
--
-- Search termina inmediatamente cuando encuentra el primer
-- candidato que cumple el perfil de dificultad.
search
    :: Board
    -> Candidate
    -> GenerationObjective
    -> DifficultyProfile
    -> SearchConfig
    -> GenerationResult

search solution initial objective profile config

    -- No necesitamos buscar si el candidato inicial ya sirve.
    | matchesDifficultyProfile profile (candidateEvaluation initial) =
        ExactDifficulty
            (candidateBoard initial)
            (candidateEvaluation initial)

    -- Sin espacio en la frontera no podemos continuar.
    | beamWidth config <= 0 =
        bestResult initial

    -- El candidato inicial ya fue evaluado por Intelligent.
    -- Por eso no cuenta dentro de maxEvaluations.
    | otherwise =
        let initialAnalysis =
                analyzeOpportunities
                    objective
                    profile
                    (candidateBoard initial)

            initialRanking =
                rankCandidate
                    profile
                    initial
                    initialAnalysis

            initialEntry =
                (initial, initialRanking)

            initialFrontier =
                if shouldKeep initial objective profile initialRanking
                    then [initialEntry]
                    else []

            initialState =
                ( 0
                , [candidateBoard initial]
                , []
                , initialEntry
                )

        in
            searchLevels
                solution
                objective
                profile
                config
                0
                initialFrontier
                initialState


-- Explora la frontera por niveles.
--
-- Cada nivel expande los candidatos de la frontera actual
-- y construye una nueva frontera limitada por beamWidth.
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

    | evaluationsUsed state >= maxEvaluations config =
        resultFromState state

    | otherwise =
        case expandFrontier
            solution
            objective
            profile
            config
            frontier
            state
        of
            -- Se encontro una solucion exacta.
            -- No se siguen explorando otros candidatos.
            Left result ->
                result

            -- No se encontro una solucion exacta en este nivel.
            Right newState ->
                let nextFrontier =
                        selectBestCandidates
                            (beamWidth config)
                            (nextCandidates newState)

                in
                    searchLevels
                        solution
                        objective
                        profile
                        config
                        (depth + 1)
                        nextFrontier
                        (clearNextFrontier newState)


-- Expande todos los candidatos de la frontera actual.
--
-- La expansion se realiza secuencialmente para poder detener
-- inmediatamente la busqueda cuando aparece una solucion exacta.
expandFrontier
    :: Board
    -> GenerationObjective
    -> DifficultyProfile
    -> SearchConfig
    -> [RankedCandidate]
    -> SearchState
    -> Either GenerationResult SearchState

expandFrontier _ _ _ config _ state
    | evaluationsUsed state >= maxEvaluations config =
        Right state

expandFrontier _ _ _ _ [] state =
    Right state

expandFrontier solution objective profile config
    ((parent, _) : remaining)
    state =

        let analysis =
                analyzeOpportunities
                    objective
                    profile
                    (candidateBoard parent)

            moves =
                generateMoves
                    objective
                    solution
                    parent
                    analysis

        in
            case expandMoves
                solution
                objective
                profile
                config
                parent
                moves
                state
            of
                Left result ->
                    Left result

                Right updatedState ->
                    expandFrontier
                        solution
                        objective
                        profile
                        config
                        remaining
                        updatedState


-- Aplica y evalua los movimientos de un candidato.
expandMoves
    :: Board
    -> GenerationObjective
    -> DifficultyProfile
    -> SearchConfig
    -> Candidate
    -> [ClueChange]
    -> SearchState
    -> Either GenerationResult SearchState

expandMoves _ _ _ config _ _ state
    | evaluationsUsed state >= maxEvaluations config =
        Right state

expandMoves _ _ _ _ _ [] state =
    Right state

expandMoves solution objective profile config parent
    (change : remaining)
    state =

        case applyClueChange (candidateBoard parent) change of

            -- El cambio no puede aplicarse.
            Nothing ->
                expandMoves
                    solution
                    objective
                    profile
                    config
                    parent
                    remaining
                    state

            Just newBoard

                -- No volvemos a explorar un tablero visitado.
                | newBoard `elem` visitedBoards state ->
                    expandMoves
                        solution
                        objective
                        profile
                        config
                        parent
                        remaining
                        state

                | otherwise ->

                    let stateWithVisited =
                            markVisited newBoard state

                        stateWithEvaluation =
                            incrementEvaluations stateWithVisited

                    in
                        case evaluate newBoard of

                            -- Un tablero invalido, sin solucion
                            -- o con multiples soluciones se descarta.
                            Left _ ->
                                expandMoves
                                    solution
                                    objective
                                    profile
                                    config
                                    parent
                                    remaining
                                    stateWithEvaluation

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
                                                candidateHistory parent ++ [change]
                                            }

                                in
                                    -- La primera solucion exacta
                                    -- termina inmediatamente Search.
                                    if matchesDifficultyProfile profile evaluation
                                        then
                                            Left
                                                (ExactDifficulty
                                                    newBoard
                                                    evaluation)

                                        else
                                            let analysis =
                                                    analyzeOpportunities
                                                        objective
                                                        profile
                                                        newBoard

                                                ranking =
                                                    rankCandidate
                                                        profile
                                                        candidate
                                                        analysis

                                                entry =
                                                    (candidate, ranking)

                                                keep =
                                                    shouldKeep
                                                        candidate
                                                        objective
                                                        profile
                                                        ranking

                                                updatedState =
                                                    if keep
                                                        then
                                                            addCandidate
                                                                entry
                                                                stateWithEvaluation
                                                        else
                                                            stateWithEvaluation

                                            in
                                                expandMoves
                                                    solution
                                                    objective
                                                    profile
                                                    config
                                                    parent
                                                    remaining
                                                    updatedState


-- Decide si un candidato puede continuar en la busqueda.
--
-- Normalmente se conserva si la heuristica le asigna un ranking.
--
-- Excepcion:
-- Al disminuir la dificultad, un candidato por encima del
-- limite debe conservarse aunque la heuristica devuelva Nothing.
-- Necesitamos poder restaurar pistas para hacerlo mas sencillo.
shouldKeep
    :: Candidate
    -> GenerationObjective
    -> DifficultyProfile
    -> Maybe CandidateRanking
    -> Bool

shouldKeep candidate objective profile ranking =
    isJust ranking
    ||
    ( objective == DecreaseDifficulty
        && isOverDifficulty
            profile
            (candidateEvaluation candidate)
    )


-- Conserva los mejores candidatos segun el ranking heuristico.
--
-- CandidateRanking deriva Ord. Se ordena de mayor a menor
-- para priorizar los candidatos con mejor ranking.
selectBestCandidates
    :: Int
    -> [RankedCandidate]
    -> [RankedCandidate]

selectBestCandidates limit =
    take limit . sortBy compareRanking
    where
        compareRanking (_, rankingA) (_, rankingB) =
            compare rankingB rankingA


-- Obtiene el resultado final a partir del mejor candidato.
resultFromState :: SearchState -> GenerationResult
resultFromState state =
    let (candidate, _) = bestCandidate state
    in
        bestResult candidate


bestResult :: Candidate -> GenerationResult
bestResult candidate =
    BestAvailable
        (candidateBoard candidate)
        (candidateEvaluation candidate)


-- Actualiza el mejor candidato encontrado.
--
-- Un candidato con ranking siempre es preferible a uno sin ranking.
-- Si ambos tienen ranking, se conserva el de mayor valor.
preferBest
    :: RankedCandidate
    -> RankedCandidate
    -> RankedCandidate

preferBest newEntry@(_, newRanking) oldEntry@(_, oldRanking)
    | newRanking > oldRanking =
        newEntry

    | otherwise =
        oldEntry


-- Agrega un candidato a la siguiente frontera y actualiza
-- el mejor candidato encontrado.

addCandidate :: RankedCandidate -> SearchState -> SearchState
addCandidate entry (used, visited, next, best) =
    ( used
    , visited
    , entry : next
    , preferBest entry best
    )


-- Elimina la frontera temporal una vez seleccionados
-- los candidatos que continuaran en el siguiente nivel.
clearNextFrontier :: SearchState -> SearchState
clearNextFrontier (used, visited, _, best) =
    (used, visited, [], best)


-- Actualiza el estado al registrar un tablero visitado.
markVisited :: Board -> SearchState -> SearchState
markVisited board (used, visited, next, best) =
    (used, board : visited, next, best)


-- Incrementa el numero de evaluaciones realizadas.
incrementEvaluations :: SearchState -> SearchState
incrementEvaluations (used, visited, next, best) =
    (used + 1, visited, next, best)


-- Acceso a los componentes del estado.
evaluationsUsed :: SearchState -> Int
evaluationsUsed (used, _, _, _) = used

visitedBoards :: SearchState -> [Board]
visitedBoards (_, visited, _, _) = visited

nextCandidates :: SearchState -> [RankedCandidate]
nextCandidates (_, _, next, _) = next

bestCandidate :: SearchState -> RankedCandidate
bestCandidate (_, _, _, best) = best
