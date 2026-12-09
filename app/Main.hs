{-# LANGUAGE OverloadedStrings #-}

module Main where

import Data.Aeson (object, (.=))
import Data.Text (Text)

import Web.Scotty (scotty, get, json)

import API.Routes (apiRoutes)


main :: IO ()
main = scotty 3000 $ do

    get "/health" $ do
        json $ object
            [ "status" .= ("ok" :: Text)
            , "message" .= ("SmartSudoku API is running" :: Text)
            ]

    apiRoutes
