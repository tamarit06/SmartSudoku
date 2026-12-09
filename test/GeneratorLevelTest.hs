-- ============================================================
-- GeneratorLevelTest (version rapida con diagnostico)
--
-- Uso:
--   cabal run generator-level-test -- [nivel] [muestras] [maxEvaluations] [maxRestarts] [segundosPorTablero]
--
--   nivel      : Easy | Medium | Hard | all     (por defecto: all)
--   muestras   : tableros por nivel              (por defecto: 3)
--   maxEvaluations : tope de evaluaciones/busqueda (por defecto: 300)
--   maxRestarts    : reinicios por tablero         (por defecto: 2)
--   segundosPorTablero : timeout por tablero       (por defecto: 60)
--
-- Ejemplos:
--   cabal run generator-level-test
--   cabal run generator-level-test -- Easy 5
--   cabal run generator-level-test -- Hard 3 1000 4 120
--
-- Para cada tablero comprueba, de forma independiente al
-- generador: validez, solucion unica, pistas minimas, nivel
-- segun evaluate, tecnicas permitidas/propias y prueba cruzada
-- con isSolvedByLogic. Para los resultados NO exactos explica
-- que nivel/tecnica tienen realmente.
-- ============================================================
module Main (main) where

import Control.Monad (forM, unless)
import Data.List (nub)
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode(..), hFlush, hSetBuffering, stdout)
import System.Timeout (timeout)
import Text.Printf (printf)
import Text.Read (readMaybe)

import Sudoku.Types (Board, boardSize)
import Sudoku.Board (getCell, isValidBoard)
import Sudoku.Solver (countSolutions)

import Sudoku.Evaluation.Classifier (difficultyLimit)
import Sudoku.Evaluation.Evaluator (evaluate)
import Sudoku.Evaluation.LogicSolver (isSolvedByLogic)
import Sudoku.Evaluation.Types
    ( Difficulty(..)
    , Evaluation(..)
    , LogicOutcome(..)
    )
import Sudoku.Logic.Types (LogicStep(..))

import Sudoku.Generator.Intelligent.Intelligent (generateIntelligentSudoku)
import Sudoku.Generator.Intelligent.Types
    ( GenerationResult(..)
    , SearchConfig(..)
    )


-- ============================================================
-- AJUSTES
-- ============================================================

data Settings = Settings
    { setLevels      :: [Difficulty]
    , setSamples     :: Int
    , setConfig      :: SearchConfig
    , setTimeoutSecs :: Int
    }

minExactRate :: Double
minExactRate = 0.60

minClues :: Int
minClues = 17

parseSettings :: [String] -> Settings
parseSettings args =
    Settings
        { setLevels      = levels
        , setSamples     = intAt 1 5
        , setTimeoutSecs = intAt 4 60
        , setConfig      = SearchConfig
            { beamWidth      = 5
            , maxDepth       = 30
            , maxEvaluations = intAt 2 300
            , maxRestarts    = intAt 3 2
            , maxMoves       = 20
            }
        }
  where
    levels = case args of
        (a : _) | Just d <- lookup a named -> [d]
        _                                  -> [minBound .. maxBound]

    named = [ ("Easy", Easy), ("Medium", Medium), ("Hard", Hard) ]

    intAt :: Int -> Int -> Int
    intAt i def = case drop i args of
        (x : _) | Just n <- readMaybe x -> n
        _                               -> def


-- ============================================================
-- MODELO
-- ============================================================

data Kind = Exact | Approximate | NoCandidate | TimedOut
    deriving (Eq, Show)

data Sample = Sample
    { sampleKind     :: Kind
    , sampleBoard    :: Maybe Board
    , sampleFailures :: [String]
    , sampleClues    :: Int
    , sampleScore    :: Int
    , sampleNote     :: String
    , sampleSeconds  :: Double
    }


-- ============================================================
-- COMPROBACIONES
-- ============================================================

countClues :: Board -> Int
countClues board =
    length
        [ ()
        | row <- [0 .. boardSize - 1]
        , col <- [0 .. boardSize - 1]
        , Just (Just _) <- [getCell board row col]
        ]

basicFailures :: Board -> [String]
basicFailures board =
    [ "tablero invalido (hay repetidos)" | not (isValidBoard board) ]
    ++
    [ "menos de " ++ show minClues ++ " pistas (" ++ show clues ++ ")"
    | clues < minClues
    ]
    ++
    [ "no tiene solucion unica (soluciones: " ++ show solutions ++ ")"
    | solutions /= 1
    ]
  where
    clues     = countClues board
    solutions = countSolutions board

levelFailures :: Difficulty -> Board -> Evaluation -> [String]
levelFailures level board returned =
    case evaluate board of
        Left err ->
            [ "evaluate falla sobre el tablero devuelto: " ++ show err ]

        Right fresh ->
            [ "la Evaluation del generador difiere de re-evaluar"
            | fresh /= returned
            ]
            ++
            [ "no se resuelve solo con logica: "
                ++ show (evaluationOutcome fresh)
            | evaluationOutcome fresh /= SolvedByLogic
            ]
            ++
            [ "evaluate lo clasifica como " ++ show (evaluationDifficulty fresh)
                ++ " y se pidio " ++ show level
            | evaluationDifficulty fresh /= Just level
            ]
            ++
            [ "usa tecnicas por encima del limite de " ++ show level
            | any ((> difficultyLimit level) . stepTechnique)
                  (evaluationSteps fresh)
            ]
            ++
            [ "no usa la tecnica propia de " ++ show level
            | level /= Easy
            , evaluationHardest fresh /= Just (difficultyLimit level)
            ]
            ++
            [ "isSolvedByLogic no lo resuelve con el limite de " ++ show level
            | not (isSolvedByLogic (difficultyLimit level) board)
            ]
            ++
            [ "es demasiado facil: se resuelve con el limite de " ++ show lower
            | level /= minBound
            , let lower = pred level
            , isSolvedByLogic (difficultyLimit lower) board
            ]

describe :: Evaluation -> String
describe ev =
    "nivel=" ++ show (evaluationDifficulty ev)
    ++ " hardest=" ++ show (evaluationHardest ev)
    ++ " outcome=" ++ show (evaluationOutcome ev)


-- ============================================================
-- UNA MUESTRA
-- ============================================================

runSample :: Settings -> Difficulty -> IO Sample
runSample settings level = do
    start  <- getCPUTime
    result <- timeout (setTimeoutSecs settings * 1000000)
                      (generateIntelligentSudoku level (setConfig settings))
    end    <- getCPUTime

    let seconds = fromIntegral (end - start) / 1.0e12 :: Double
        blank   = Sample NoCandidate Nothing [] 0 0 "" seconds

    pure $ case result of
        Nothing ->
            blank { sampleKind = TimedOut
                  , sampleNote = "supero el timeout" }

        Just NoCandidateFound ->
            blank { sampleNote = "el generador no devolvio ningun tablero" }

        Just (ExactDifficulty board ev) ->
            blank { sampleKind     = Exact
                  , sampleBoard    = Just board
                  , sampleFailures = basicFailures board
                                     ++ levelFailures level board ev
                  , sampleClues    = countClues board
                  , sampleScore    = evaluationScore ev
                  , sampleNote     = describe ev
                  }

        Just (BestAvailable board ev) ->
            blank { sampleKind     = Approximate
                  , sampleBoard    = Just board
                  , sampleFailures = basicFailures board
                  , sampleClues    = countClues board
                  , sampleScore    = evaluationScore ev
                  , sampleNote     = describe ev
                  }


-- ============================================================
-- NIVEL
-- ============================================================

data LevelReport = LevelReport
    { reportLevel     :: Difficulty
    , reportSamples   :: [Sample]
    , reportExactRate :: Double
    , reportPassed    :: Bool
    }

runLevel :: Settings -> Difficulty -> IO LevelReport
runLevel settings level = do
    printf "\n=== %s (%d tableros) ===\n" (show level) (setSamples settings)

    samples <- forM [1 .. setSamples settings] $ \i -> do
        printf "  #%02d  generando... " i
        hFlush stdout
        s <- runSample settings level
        printf "%-11s pistas=%2d score=%3d %.1fs%s\n"
            (show (sampleKind s))
            (sampleClues s)
            (sampleScore s)
            (sampleSeconds s)
            (if null (sampleFailures s) then "" else "  <-- FALLO" :: String)
        unless (null (sampleNote s)) $
            putStrLn ("        " ++ sampleNote s)
        mapM_ (\f -> putStrLn ("        - " ++ f)) (sampleFailures s)
        hFlush stdout
        pure s

    let boards    = [b | Just b <- map sampleBoard samples]
        exact     = length (filter ((== Exact) . sampleKind) samples)
        bugs      = length (filter (not . null . sampleFailures) samples)
        exactRate = fromIntegral exact / fromIntegral (setSamples settings)
        noRepeats = length (nub boards) == length boards

    unless noRepeats $ putStrLn "  FALLO: hay tableros repetidos"

    pure LevelReport
        { reportLevel     = level
        , reportSamples   = samples
        , reportExactRate = exactRate
        , reportPassed    = bugs == 0 && noRepeats && exactRate >= minExactRate
        }


-- ============================================================
-- RESUMEN Y MAIN
-- ============================================================

printSummary :: [LevelReport] -> IO ()
printSummary reports = do
    putStrLn "\n==================== RESUMEN ===================="
    printf "%-8s %8s %8s %8s %8s %8s\n"
        ("Nivel" :: String) ("Exactos" :: String) ("Aprox." :: String)
        ("Sin res." :: String) ("Timeout" :: String) ("Estado" :: String)
    mapM_ row reports
  where
    count k r = length (filter ((== k) . sampleKind) (reportSamples r))
    row r =
        printf "%-8s %7.0f%% %8d %8d %8d %8s\n"
            (show (reportLevel r))
            (reportExactRate r * 100)
            (count Approximate r)
            (count NoCandidate r)
            (count TimedOut r)
            (if reportPassed r then "OK" else "FALLO" :: String)

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    settings <- parseSettings <$> getArgs

    let cfg = setConfig settings
    printf "Niveles: %s | muestras: %d | maxEvaluations: %d | maxRestarts: %d | timeout: %ds\n"
        (show (setLevels settings)) (setSamples settings)
        (maxEvaluations cfg) (maxRestarts cfg) (setTimeoutSecs settings)

    reports <- mapM (runLevel settings) (setLevels settings)
    printSummary reports

    if all reportPassed reports
        then putStrLn "\nRESULTADO: TODOS LOS NIVELES CORRECTOS" >> exitSuccess
        else putStrLn "\nRESULTADO: HAY NIVELES CON FALLOS"      >> exitFailure
