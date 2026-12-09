module Sudoku.Random
    ( shuffleList
    ) where

import System.Random (randomRIO)
-- Mezcla aleatoriamente los elementos de una lista.
shuffleList :: [a] -> IO [a]
shuffleList [] = pure []

shuffleList elements = do
    index <- randomRIO (0, length elements - 1)

    let (before, selected : after) =
            splitAt index elements

    rest <- shuffleList (before ++ after)

    pure (selected : rest)

