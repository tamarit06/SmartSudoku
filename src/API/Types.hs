{-# LANGUAGE OverloadedStrings #-}

module API.Types
    ( GenerateSudokuRequest(..)
    , GenerateSudokuResponse(..)
    , GenerationStatus(..)
    ) where

import Data.Aeson
    ( FromJSON(..)
    , ToJSON(..)
    , withObject
    , withText
    , object
    , (.:)
    , (.=)
    )

import Data.Text (Text)

import Sudoku.Types (Board)
import Sudoku.Evaluation.Types (Difficulty(..))

import Sudoku.Evaluation.Types (Evaluation(..))
-- Request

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


-- Response

data GenerationStatus
    = Exact
    | BestAvailableStatus
    deriving (Eq, Show)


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


difficultyToText :: Difficulty -> Text
difficultyToText Easy   = "Easy"
difficultyToText Medium = "Medium"
difficultyToText Hard   = "Hard"


statusToText :: GenerationStatus -> Text
statusToText Exact              = "exact"
statusToText BestAvailableStatus = "bestAvailable"
