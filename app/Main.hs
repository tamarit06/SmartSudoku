
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Data.Aeson (object, (.=))
import Data.Text (Text)

import Web.Scotty
    ( scotty
    , get
    , json
    , middleware
    )

import Network.Wai.Middleware.Cors
    ( CorsResourcePolicy(..)
    , cors
    , simpleCorsResourcePolicy
    )

import Network.HTTP.Types.Header (hContentType)

import API.Routes (apiRoutes)


corsPolicy :: CorsResourcePolicy
corsPolicy = simpleCorsResourcePolicy
    { corsOrigins = Just
    ( [ "http://localhost:5500"
      , "http://127.0.0.1:5500"
      ]
    , False
    )
    , corsMethods = ["GET", "POST", "OPTIONS"]
    , corsRequestHeaders = [hContentType]
    }


main :: IO ()
main = scotty 3000 $ do

    middleware $ cors (const $ Just corsPolicy)

    get "/health" $ do
        json $ object
            [ "status" .= ("ok" :: Text)
            , "message" .= ("SmartSudoku API is running" :: Text)
            ]

    apiRoutes
