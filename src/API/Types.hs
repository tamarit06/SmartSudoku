
{-# LANGUAGE OverloadedStrings #-}

module API.Types
    ( GenerateSudokuRequest(..)
    , GenerateSudokuResponse(..)
    , RandomSudokuResponse(..)
    , GenerationStatus(..)
    , SolveLogicallyRequest(..)
    , SolveLogicallyResponse(..)
    ) where

import Data.Aeson
    ( FromJSON(..)
    , ToJSON(..)
    ,Value
    , withObject
    , withText
    , object
    , (.:)
    , (.=)
    )

import Data.Text (Text)

import Sudoku.Types 
import Sudoku.Evaluation.Types (Difficulty(..), Evaluation(..))
import Data.Aeson
    ( FromJSON(..)
    , ToJSON(..)
    , withObject
    , withText
    , object
    , (.:)
    , (.=)
    )

import Sudoku.Logic.Types
    ( Technique(..)
    , LogicStep(..)
    , StepEffect(..)
    , SolverState(..)
    )

import Sudoku.Regions (Region(..))
import Sudoku.Evaluation.Types
    ( Difficulty(..)
    , Evaluation(..)
    , LogicRun(..)
    , LogicOutcome(..)
    )


-- Request: generacion inteligente

data GenerateSudokuRequest = GenerateSudokuRequest
    { requestedDifficulty :: Difficulty
    } deriving (Eq, Show)


instance FromJSON GenerateSudokuRequest where
    parseJSON = withObject "GenerateSudokuRequest" $ \obj -> do
        difficulty <- obj .: "difficulty"
        pure $ GenerateSudokuRequest difficulty


instance FromJSON Difficulty where
    parseJSON = withText "Difficulty" $ \value ->
        case value of
            "Easy"   -> pure Easy
            "Medium" -> pure Medium
            "Hard"   -> pure Hard
            _        -> fail "Difficulty must be Easy, Medium or Hard"


-- Estados de generacion inteligente

data GenerationStatus
    = Exact
    | BestAvailableStatus
    deriving (Eq, Show)


-- Response: generacion inteligente

data GenerateSudokuResponse = GenerateSudokuResponse
    { responseBoard :: Board
    , responseRequestedDifficulty :: Difficulty
    , responseAchievedDifficulty :: Maybe Difficulty
    , responseStatus :: GenerationStatus
    } deriving (Eq, Show)


instance ToJSON GenerateSudokuResponse where
    toJSON response = object
        [ "board" .= responseBoard response
        , "requestedDifficulty" .=
            difficultyToText (responseRequestedDifficulty response)
        , "achievedDifficulty" .=
            fmap difficultyToText (responseAchievedDifficulty response)
        , "status" .= statusToText (responseStatus response)
        ]


-- Response: generacion aleatoria

newtype RandomSudokuResponse = RandomSudokuResponse
    { randomResponseBoard :: Board
    } deriving (Eq, Show)


instance ToJSON RandomSudokuResponse where
    toJSON response = object
        [ "board" .= randomResponseBoard response
        ]


-- Conversiones a JSON

difficultyToText :: Difficulty -> Text
difficultyToText Easy   = "Easy"
difficultyToText Medium = "Medium"
difficultyToText Hard   = "Hard"


statusToText :: GenerationStatus -> Text
statusToText Exact               = "exact"
statusToText BestAvailableStatus = "bestAvailable"


-- Request: resolver Sudoku mediante tecnicas logicas.

newtype SolveLogicallyRequest = SolveLogicallyRequest
    { logicalRequestBoard :: Board
    } deriving (Eq, Show)


instance FromJSON SolveLogicallyRequest where
    parseJSON = withObject "SolveLogicallyRequest" $ \obj -> do
        board <- obj .: "board"
        pure $ SolveLogicallyRequest board


-- Response: resultado de la resolucion logica.

data SolveLogicallyResponse = SolveLogicallyResponse
    { logicalResponseOutcome :: LogicOutcome
    , logicalResponseSteps :: [LogicStep]
    , logicalResponseFinalBoard :: Board
    , logicalResponseRemainingCells :: Int
    } deriving (Eq, Show)


instance ToJSON SolveLogicallyResponse where
    toJSON response = object
        [ "outcome" .= outcomeToText
            (logicalResponseOutcome response)
        , "steps" .= logicalResponseSteps response
        , "finalBoard" .= logicalResponseFinalBoard response
        , "remainingCells" .= logicalResponseRemainingCells response
        ]


-- Resultado final del solver.

outcomeToText :: LogicOutcome -> Text
outcomeToText SolvedByLogic = "solved"
outcomeToText (Stuck _) = "stuck"
outcomeToText Contradiction = "contradiction"


-- Serializacion de las tecnicas.

instance ToJSON Technique where
    toJSON NakedSingle = "NakedSingle"
    toJSON HiddenSingle = "HiddenSingle"
    toJSON LockedCandidates = "LockedCandidates"
    toJSON NakedPair = "NakedPair"


-- Serializacion de las regiones.

instance ToJSON Region where
    toJSON (RowRegion index) = object
        [ "type" .= ("row" :: Text)
        , "index" .= index
        ]

    toJSON (ColumnRegion index) = object
        [ "type" .= ("column" :: Text)
        , "index" .= index
        ]

    toJSON (BlockRegion index) = object
        [ "type" .= ("block" :: Text)
        , "index" .= index
        ]


-- Serializacion de los pasos logicos.

instance ToJSON LogicStep where
    toJSON step = object
        [ "technique" .= stepTechnique step
        , "region" .= stepRegion step
        , "effect" .= stepEffect step
        ]


-- Serializacion de los cambios realizados.

instance ToJSON StepEffect where
    toJSON (Placement move) = object
        [ "type" .= ("placement" :: Text)
        , "row" .= moveRow move
        , "column" .= moveColumn move
        , "value" .= moveNumber move
        ]

    toJSON (Elimination eliminations) = object
        [ "type" .= ("elimination" :: Text)
        , "eliminations" .=
            map eliminationToJSON eliminations
        ]


eliminationToJSON :: (Position, Int) -> Value
eliminationToJSON ((row, column), number) = object
    [ "row" .= row
    , "column" .= column
    , "value" .= number
    ]