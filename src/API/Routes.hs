
{-# LANGUAGE OverloadedStrings #-}

module API.Routes
    ( apiRoutes
    ) where

import Web.Scotty
    ( ScottyM
    , post
    , json
    , jsonData
    , status
    , ActionM
    )

import Network.HTTP.Types.Status
    ( status500
    ,status422
    )

import Control.Monad.IO.Class (liftIO)

import Data.Aeson (object, (.=))
import Data.Text (Text)

import API.Types

import API.Services.GeneratorService
    ( generateSudoku
    , generateRandomSudoku
    )

import Sudoku.Generator.Intelligent.Types
    ( GenerationResult(..)
    )

import Sudoku.Evaluation.Types
    ( evaluationDifficulty
    )

import API.Services.LogicSolverService
    ( solveSudokuLogically )

import Sudoku.Evaluation.Types
    ( LogicRun(..)
    , LogicOutcome(..)
    )

import Sudoku.Logic.Types
    ( SolverState(..) )
import qualified Data.Text as T

apiRoutes :: ScottyM ()
apiRoutes = do

    -- Generacion inteligente por dificultad

    post "/api/sudoku/generate" $ do

        request <- jsonData :: ActionM GenerateSudokuRequest

        result <- liftIO $
            generateSudoku (requestedDifficulty request)

        case result of

            ExactDifficulty board evaluation ->
                json $ GenerateSudokuResponse
                    board
                    (requestedDifficulty request)
                    (evaluationDifficulty evaluation)
                    Exact

            BestAvailable board evaluation ->
                json $ GenerateSudokuResponse
                    board
                    (requestedDifficulty request)
                    (evaluationDifficulty evaluation)
                    BestAvailableStatus

            NoCandidateFound -> do
                status status422
                json $ object
                    [ "error" .=
                        ("No Sudoku candidate could be generated" :: Text)
                    ]


    -- Generacion aleatoria con evaluacion de dificultad.

   
    -- Generacion aleatoria con evaluacion de dificultad.

    post "/api/sudoku/generate/random" $ do

        result <- liftIO generateRandomSudoku

        case result of

            Just (Right (board, solution, difficulty)) ->

                json $ object
                    [ "board" .= board
                    , "solution" .= solution
                    , "difficulty" .=
                        maybe
                            ("Unclassified" :: Text)
                            (T.pack . show)
                            difficulty
                    ]

            Just (Left evaluationError) -> do

                status status500

                json $ object
                    [ "error" .=
                        ( "Generated Sudoku could not be evaluated: "
                            <> T.pack (show evaluationError)
                        )
                    ]

            Nothing -> do

                status status500

                json $ object
                    [ "error" .=
                        ("Could not generate Sudoku" :: Text)
                    ]




    -- Resolucion mediante tecnicas logicas.

    post "/api/sudoku/solve/logically" $ do

        request <- jsonData :: ActionM SolveLogicallyRequest

        let board = logicalRequestBoard request
            result = solveSudokuLogically board
            finalState = runFinal result

            response = SolveLogicallyResponse
                { logicalResponseOutcome = runOutcome result
                , logicalResponseSteps = runSteps result
                , logicalResponseFinalBoard = stateBoard finalState
                , logicalResponseRemainingCells =
                    length (stateCandidates finalState)
                }

        json response