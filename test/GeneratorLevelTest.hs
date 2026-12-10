
-- ============================================================
-- GeneratorLevelTest
--
-- Bateria de diagnostico y comparacion de configuraciones.
--
-- Uso:
--   cabal run generator-level-test
--   cabal run generator-level-test -- Hard
--   cabal run generator-level-test -- Medium 3
--   cabal run generator-level-test -- all 5
--
-- Argumentos:
--   nivel   : Easy | Medium | Hard | all
--   muestras: cantidad de tableros por nivel y configuracion
--
-- Se prueban automaticamente cinco perfiles:
--   Fast, Low, Medium, High, Extended.
--
-- Cada muestra comprueba:
--   - Validez del tablero.
--   - Solucion unica.
--   - Minimo de pistas.
--   - Consistencia de Evaluation.
--   - Dificultad real.
--   - Tecnicas permitidas.
--   - Tecnica propia del nivel.
--   - isSolvedByLogic.
--
-- Los resultados aproximados tambien se reevalúan para
-- identificar su dificultad real.
--
-- El tiempo de generacion se mide por separado de las
-- comprobaciones posteriores.
-- ============================================================

module Main (main) where

import Control.Monad (forM, unless)
import qualified Control.Exception as E

import Data.List (nub, sort)

import GHC.Clock (getMonotonicTimeNSec)

import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode(..), hFlush, hSetBuffering, stdout)
import System.Timeout (timeout)

import Text.Printf (printf)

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

import Sudoku.Generator.Intelligent.Intelligent
    ( generateIntelligentSudoku )

import Sudoku.Generator.Intelligent.Types
    ( GenerationResult(..)
    , SearchConfig(..)
    )

import Data.Word (Word64)

import Sudoku.Evaluation.Types
    ( Difficulty(..)
    , Evaluation(..)
    , EvaluationError
    )
-- ============================================================
-- CONFIGURACIONES
-- ============================================================

data Profile = Profile
    { profileName    :: String
    , profileConfig  :: SearchConfig
    , profileTimeout :: Int
    }

profiles :: [Profile]
profiles =
    [ makeProfile "Fast"     100 1 10
    , makeProfile "Low"      300 2 20
    , makeProfile "Medium"   500 3 40
    , makeProfile "High"    1000 4 90
    , makeProfile "Extended" 1500 5 120
    ]

makeProfile :: String -> Int -> Int -> Int -> Profile
makeProfile name evaluations restarts seconds =
    Profile
        { profileName = name
        , profileConfig = SearchConfig
            { beamWidth      = 5
            , maxDepth       = 30
            , maxEvaluations = evaluations
            , maxRestarts    = restarts
            , maxMoves       = 20
            }
        , profileTimeout = seconds
        }


-- ============================================================
-- AJUSTES
-- ============================================================

data Settings = Settings
    { setLevels  :: [Difficulty]
    , setSamples :: Int
    }

minExactRate :: Double
minExactRate = 0.60

minClues :: Int
minClues = 17

parseSettings :: [String] -> Settings
parseSettings args =
    Settings
        { setLevels  = levels
        , setSamples = max 1 (intAt 1 2)
        }
  where
    levels = case args of
        (a : _) | Just d <- lookup a named -> [d]
        _                                  -> [minBound .. maxBound]

    named =
        [ ("Easy", Easy)
        , ("Medium", Medium)
        , ("Hard", Hard)
        ]

    intAt :: Int -> Int -> Int
    intAt i def =
        case drop i args of
            (x : _) ->
                case reads x of
                    [(n, "")] -> n
                    _         -> def
            _ -> def


-- ============================================================
-- RESULTADOS
-- ============================================================

data Kind
    = Exact
    | Approximate
    | NoCandidate
    | TimedOut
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

data LevelReport = LevelReport
    { reportLevel     :: Difficulty
    , reportSamples   :: [Sample]
    , reportExactRate :: Double
    , reportPassed    :: Bool
    }


-- ============================================================
-- UTILIDADES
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
    [ "tablero invalido (hay repetidos)"
    | not (isValidBoard board)
    ]
    ++
    [ "menos de " ++ show minClues
        ++ " pistas (" ++ show clues ++ ")"
    | clues < minClues
    ]
    ++
    [ "no tiene solucion unica (soluciones: "
        ++ show solutions ++ ")"
    | solutions /= 1
    ]
  where
    clues     = countClues board
    solutions = countSolutions board


describe :: Evaluation -> String
describe ev =
    "nivel=" ++ show (evaluationDifficulty ev)
    ++ " hardest=" ++ show (evaluationHardest ev)
    ++ " outcome=" ++ show (evaluationOutcome ev)


-- ============================================================
-- DIAGNOSTICO DE DIFICULTAD
-- ============================================================

evaluationFailures
    :: Difficulty
    -> Board
    -> Evaluation
    -> Evaluation
    -> [String]

evaluationFailures level board returned fresh =
    [ "la Evaluation del generador difiere de re-evaluar"
    | fresh /= returned
    ]
    ++
    [ "no se resuelve solo con logica: "
        ++ show (evaluationOutcome fresh)
    | evaluationOutcome fresh /= SolvedByLogic
    ]
    ++
    [ "evaluate lo clasifica como "
        ++ show (evaluationDifficulty fresh)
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
    [ "es demasiado facil: se resuelve con el limite de "
        ++ show lower
    | level /= minBound
    , let lower = pred level
    , isSolvedByLogic (difficultyLimit lower) board
    ]


-- ============================================================
-- VALIDACION DE UN TABLERO
-- ============================================================

validateBoard
    :: Difficulty
    -> Bool
    -> Board
    -> Evaluation
    -> [String]

validateBoard level mustBeExact board returned =
    basicFailures board
    ++
    case evaluate board of
        Left err ->
            [ "evaluate falla sobre el tablero devuelto: "
                ++ show err
            ]

        Right fresh ->
            [ "la Evaluation del generador difiere de re-evaluar"
            | fresh /= returned
            ]
            ++
            if mustBeExact
                then evaluationFailures level board returned fresh
                else
                    [ "el candidato aproximado no se resuelve con logica"
                    | evaluationOutcome fresh /= SolvedByLogic
                    ]


-- ============================================================
-- UNA MUESTRA
-- ============================================================

runSample :: Profile -> Difficulty -> IO Sample
runSample profile level = do

    start <- getMonotonicTimeNSec

    result <- timeout
        (profileTimeout profile * 1000000)
        (do
            generated <- generateIntelligentSudoku
                level
                (profileConfig profile)

            -- Fuerza la evaluacion completa del resultado para
            -- evitar medir solamente la construccion perezosa.
            _ <- E.evaluate (length (show generated))

            pure generated
        )

    end <- getMonotonicTimeNSec

    let seconds =
            fromIntegral (end - start) / 1.0e9 :: Double

        blank =
            Sample NoCandidate Nothing [] 0 0 "" seconds

    pure $ case result of

        Nothing ->
            blank
                { sampleKind = TimedOut
                , sampleNote = "supero el timeout"
                }

        Just NoCandidateFound ->
            blank
                { sampleKind = NoCandidate
                , sampleNote = "el generador no encontro candidato"
                }

        Just (ExactDifficulty board ev) ->
            blank
                { sampleKind = Exact
                , sampleBoard = Just board
                , sampleFailures =
                    validateBoard level True board ev
                , sampleClues = countClues board
                , sampleScore = evaluationScore ev
                , sampleNote =
                    "objetivo=" ++ show level
                    ++ " | " ++ describe ev
                }

        Just (BestAvailable board ev) ->
            blank
                { sampleKind = Approximate
                , sampleBoard = Just board
                , sampleFailures =
                    validateBoard level False board ev
                , sampleClues = countClues board
                , sampleScore = evaluationScore ev
                , sampleNote =
                    "objetivo=" ++ show level
                    ++ " | CANDIDATO APROXIMADO | "
                    ++ describe ev
                }


-- ============================================================
-- ESTADISTICAS
-- ============================================================

average :: [Double] -> Double
average [] = 0
average xs = sum xs / fromIntegral (length xs)

median :: [Double] -> Double
median [] = 0
median xs
    | odd n     = sorted !! (n `div` 2)
    | otherwise =
        (sorted !! (n `div` 2 - 1)
        + sorted !! (n `div` 2)) / 2
  where
    sorted = sort xs
    n = length xs

countKind :: Kind -> [Sample] -> Int
countKind kind =
    length . filter ((== kind) . sampleKind)

countFailures :: [Sample] -> Int
countFailures =
    length . filter (not . null . sampleFailures)

sampleTimes :: [Sample] -> [Double]
sampleTimes = map sampleSeconds

printStatistics :: [Sample] -> IO ()
printStatistics samples = do

    let times = sampleTimes samples

    printf "  Tiempo medio:       %.2fs\n" (average times)
    printf "  Tiempo mediano:     %.2fs\n" (median times)

    printf "  Tiempo minimo:      %.2fs\n"
        (if null times then 0 else minimum times)

    printf "  Tiempo maximo:      %.2fs\n"
        (if null times then 0 else maximum times)

    printf "  Exactos:            %d\n"
        (countKind Exact samples)

    printf "  Aproximados:        %d\n"
        (countKind Approximate samples)

    printf "  Sin candidato:      %d\n"
        (countKind NoCandidate samples)

    printf "  Timeouts:           %d\n"
        (countKind TimedOut samples)

    printf "  Tableros invalidos: %d\n"
        (countFailures samples)


-- ============================================================
-- EXPERIMENTO POR NIVEL Y CONFIGURACION
-- ============================================================

runExperiment
    :: Settings
    -> Profile
    -> Difficulty
    -> IO LevelReport

runExperiment settings profile level = do

    let cfg = profileConfig profile

    putStrLn "\n------------------------------------------------------------"

    printf "PERFIL: %s | NIVEL: %s | MUESTRAS: %d\n"
        (profileName profile)
        (show level)
        (setSamples settings)

    printf "Evaluaciones=%d | Reinicios=%d | Beam=%d | Depth=%d | Moves=%d | Timeout=%ds\n"
        (maxEvaluations cfg)
        (maxRestarts cfg)
        (beamWidth cfg)
        (maxDepth cfg)
        (maxMoves cfg)
        (profileTimeout profile)

    putStrLn "------------------------------------------------------------"

    samples <- forM [1 .. setSamples settings] $ \i -> do

        printf "  #%02d generando... " i
        hFlush stdout

        sample <- runSample profile level

        printf "%-11s pistas=%2d score=%3d tiempo=%7.2fs%s\n"
            (show (sampleKind sample))
            (sampleClues sample)
            (sampleScore sample)
            (sampleSeconds sample)
            (if null (sampleFailures sample)
                then ""
                else " <-- VALIDACION FALLIDA" :: String)

        unless (null (sampleNote sample)) $
            putStrLn ("       " ++ sampleNote sample)

        mapM_ (\failure ->
            putStrLn ("       - " ++ failure)
            ) (sampleFailures sample)

        hFlush stdout

        pure sample

    let boards =
            [ board
            | Just board <- map sampleBoard samples
            ]

        noRepeats =
            length (nub boards) == length boards

        exact =
            countKind Exact samples

        exactRate =
            fromIntegral exact
            / fromIntegral (setSamples settings)

        bugs =
            countFailures samples

        passed =
            bugs == 0
            && noRepeats
            && exactRate >= minExactRate

    unless noRepeats $
        putStrLn "  ADVERTENCIA: hay tableros repetidos en este experimento"

    putStrLn "\n  ESTADISTICAS DEL EXPERIMENTO:"
    printStatistics samples

    pure LevelReport
        { reportLevel = level
        , reportSamples = samples
        , reportExactRate = exactRate
        , reportPassed = passed
        }


-- ============================================================
-- RESUMEN GLOBAL
-- ============================================================

printGlobalSummary
    :: [(String, Difficulty, LevelReport)]
    -> IO ()

printGlobalSummary reports = do

    putStrLn "\n\n============================================================"
    putStrLn "                 RESUMEN GLOBAL"
    putStrLn "============================================================"

    printf "%-11s %-8s %8s %8s %8s %8s %9s %8s\n"
        ("Perfil" :: String)
        ("Nivel" :: String)
        ("Exactos" :: String)
        ("Aprox." :: String)
        ("SinRes." :: String)
        ("Timeout" :: String)
        ("Media(s)" :: String)
        ("Estado" :: String)

    mapM_ printRow reports

    putStrLn "============================================================"

  where

    printRow (name, level, report) = do

        let samples = reportSamples report

        printf "%-11s %-8s %7.0f%% %8d %8d %8d %9.2f %8s\n"
            name
            (show level)
            (reportExactRate report * 100)
            (countKind Approximate samples)
            (countKind NoCandidate samples)
            (countKind TimedOut samples)
            (average (sampleTimes samples))
            (if reportPassed report
                then "OK"
                else "FALLO" :: String)


-- ============================================================
-- ANALISIS COMPARATIVO
-- ============================================================

printComparativeAnalysis
    :: [(String, Difficulty, LevelReport)]
    -> IO ()

printComparativeAnalysis reports = do

    putStrLn "\n\n============================================================"
    putStrLn "              ANALISIS COMPARATIVO"
    putStrLn "============================================================"

    mapM_ analyzeLevel [Easy, Medium, Hard]

  where

    analyzeLevel level = do

        let selected =
                [ (name, report)
                | (name, currentLevel, report) <- reports
                , currentLevel == level
                ]

        putStrLn ("\nNivel: " ++ show level)

        mapM_ printProfile selected

        let exactRates =
                [ reportExactRate report
                | (_, report) <- selected
                ]

            times =
                [ average (sampleTimes (reportSamples report))
                | (_, report) <- selected
                ]

        case selected of
            [] -> pure ()

            _ -> do
                printf "  Mejor tasa exacta: %.1f%%\n"
                    (maximum exactRates * 100)

                printf "  Menor tiempo medio: %.2fs\n"
                    (minimum times)

    printProfile (name, report) = do

        let samples = reportSamples report

        printf "  %-11s exactos=%5.1f%% media=%7.2fs mediana=%7.2fs aprox=%d timeout=%d\n"
            name
            (reportExactRate report * 100)
            (average (sampleTimes samples))
            (median (sampleTimes samples))
            (countKind Approximate samples)
            (countKind TimedOut samples)


-- ============================================================
-- MAIN
-- ============================================================

main :: IO ()
main = do

    hSetBuffering stdout LineBuffering

    settings <- parseSettings <$> getArgs

    putStrLn "\n============================================================"
    putStrLn "       GENERATOR LEVEL - DIAGNOSTIC BENCHMARK"
    putStrLn "============================================================"

    printf "Niveles: %s\n" (show (setLevels settings))
    printf "Muestras por configuracion: %d\n" (setSamples settings)
    printf "Perfiles: %d\n" (length profiles)

    putStrLn "\nADVERTENCIA: los experimentos pueden tardar bastante."
    putStrLn "Se ejecutan secuencialmente para evitar competencia por CPU."

    reports <- forM
        [ (profile, level)
        | profile <- profiles
        , level <- setLevels settings
        ]
        $ \(profile, level) -> do

            report <- runExperiment settings profile level

            pure
                ( profileName profile
                , level
                , report
                )

    printGlobalSummary reports
    printComparativeAnalysis reports

    let allPassed =
            all
                (\(_, _, report) -> reportPassed report)
                reports

    if allPassed
        then do
            putStrLn "\nRESULTADO: TODOS LOS EXPERIMENTOS SUPERAN LOS CRITERIOS."
            exitSuccess

        else do
            putStrLn "\nRESULTADO: HAY CONFIGURACIONES QUE NECESITAN REVISION."
            exitFailure
