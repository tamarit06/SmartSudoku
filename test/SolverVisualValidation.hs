
module Main where

import Control.Exception (evaluate)
import Control.Monad (when)
import System.CPUTime (getCPUTime)
import System.IO (hFlush, stdout)

import Sudoku.Types
import Sudoku.Board
import Sudoku.Evaluation.Types
import Sudoku.Evaluation.LogicSolver
import Sudoku.Logic.Types
import Sudoku.Logic.Step (applyStep,initializeSolverState)

-- Sudoku de prueba.
-- El punto representa una celda vacia.
puzzle :: Board
puzzle =
    map (map parseCell)
        [ "6.83....4"
        , "4.....296"
        , "..9......"
        , "...8..5.."
        , "..6......"
        , "..712...."
        , "....3.7.."
        , "....4..28"
        , "5....9.4."
        ]

parseCell :: Char -> Cell
parseCell '0' = Nothing
parseCell '.' = Nothing
parseCell c   = Just (read [c])


main :: IO ()
main = do
    putStrLn ""
    putStrLn "======================================"
    putStrLn "       SMART SUDOKU - SOLVER"
    putStrLn "       LOGICAL VALIDATION"
    putStrLn "======================================"

    putStrLn ""
    putStrLn "Sudoku inicial:"
    renderBoard puzzle []

    if not (isValidBoard puzzle)
        then putStrLn "ERROR: el tablero inicial no es valido."
        else do
            putStrLn ""
            putStrLn "Tecnicas permitidas:"
            putStrLn "Naked Single"
            putStrLn "Hidden Single"
            putStrLn "Locked Candidates"
            putStrLn "Naked Pair"

            putStrLn ""
            putStrLn "Presiona Enter para comenzar..."
            _ <- getLine

            start <- getCPUTime

            let result =
                    solveLogically NakedPair puzzle

            let steps = runSteps result
                finalState = runFinal result
                finalBoard = stateBoard finalState

            -- Fuerza la evaluacion antes de detener el cronometro.
            _ <- evaluate
                (length steps
                    + boardChecksum finalBoard
                    + length (stateCandidates finalState))

            end <- getCPUTime

            let elapsed =
                    fromIntegral (end - start) / 1.0e12 :: Double

            putStrLn ""
            putStrLn "======================================"
            putStrLn "       EJECUCION DEL SOLVER"
            putStrLn "======================================"

            replayedState <- replaySteps
                (initializeSolverStateForReplay puzzle)
                steps

            putStrLn ""
            putStrLn "======================================"
            putStrLn "       RESULTADO FINAL"
            putStrLn "======================================"

            putStrLn "Tablero final:"
            renderBoard finalBoard []

            putStrLn ""
            putStrLn $ "Resultado: " ++ show (runOutcome result)
            putStrLn $ "Tablero completo: " ++ show (isComplete finalBoard)
            putStrLn $ "Tablero valido: " ++ show (isValidBoard finalBoard)
            putStrLn $ "Pistas originales conservadas: "
                ++ show (preservesClues puzzle finalBoard)

            putStrLn $ "Casillas vacias: "
                ++ show (length (stateCandidates finalState))

            putStrLn $ "Pasos logicos registrados: "
                ++ show (length steps)

            putStrLn $ "Tiempo de ejecucion: "
                ++ show elapsed ++ " segundos"

            putStrLn $ "Reproduccion coincide con resultado: "
                ++ show (replayedState == finalState)

            putStrLn ""
            case runOutcome result of
                SolvedByLogic ->
                    putStrLn
                        "VALIDACION CORRECTA: Sudoku resuelto mediante logica."

                Stuck remaining ->
                    putStrLn
                        ("ATASCO: no se pudo continuar. Casillas vacias: "
                            ++ show remaining)

                Contradiction ->
                    putStrLn
                        "ERROR: se detecto una contradiccion."


-- Inicializa el estado para reproducir la traza.
-- Se utiliza la misma funcion de inicializacion del solucionador.
initializeSolverStateForReplay :: Board -> SolverState
initializeSolverStateForReplay =initializeSolverState


-- Reproduce los pasos logicos en orden.
replaySteps :: SolverState -> [LogicStep] -> IO SolverState
replaySteps state [] =
    return state

replaySteps state (step:rest) = do
    putStrLn ""
    showStep step

    case applyStep step state of
        Nothing -> do
            putStrLn "ERROR: el paso no pudo aplicarse."
            replaySteps state rest

        Just nextState -> do
            let affected = positionsAffected (stepEffect step)

            renderBoard (stateBoard nextState) affected

            showCandidates nextState affected

            putStrLn ""
            putStr "Presiona Enter para continuar..."
            hFlush stdout
            _ <- getLine

            replaySteps nextState rest


-- Obtiene las posiciones afectadas por cada paso.
positionsAffected :: StepEffect -> [Position]
positionsAffected effect =
    case effect of
        Placement move ->
            [(moveRow move, moveColumn move)]

        Elimination eliminations ->
            map fst eliminations


-- Muestra la informacion de cada deduccion.
showStep :: LogicStep -> IO ()
showStep step = do
    putStrLn $ "[TECNICA] " ++ show (stepTechnique step)

    case stepRegion step of
        Nothing ->
            putStrLn "Region: no especificada"

        Just region ->
            putStrLn $ "Region: " ++ show region

    case stepEffect step of
        Placement move -> do
            putStrLn "[COLOCACION]"
            putStrLn $ "Numero: " ++ show (moveNumber move)
            putStrLn $ "Posicion: "
                ++ show (moveRow move, moveColumn move)

        Elimination eliminations -> do
            putStrLn "[ELIMINACION DE CANDIDATOS]"
            mapM_ showElimination eliminations
  where
    showElimination (position, number) =
        putStrLn
            ("Se elimina " ++ show number
                ++ " de " ++ show position)


-- Muestra los candidatos restantes de las casillas afectadas.
showCandidates :: SolverState -> [Position] -> IO ()
showCandidates state positions = do
    case positions of
        [] -> return ()
        _ -> do
            putStrLn ""
            putStrLn "Candidatos despues de la deduccion:"

            mapM_ showPosition positions
  where
    showPosition position =
        case lookup position (stateCandidates state) of
            Nothing ->
                putStrLn
                    (show position ++ ": casilla resuelta")

            Just candidates ->
                putStrLn
                    (show position ++ ": " ++ show candidates)


-- Dibuja el tablero y resalta las posiciones afectadas.
renderBoard :: Board -> [Position] -> IO ()
renderBoard board selected = do
    putStrLn "+-------+-------+-------+"

    mapM_ renderRow (zip [0..] board)

  where
    renderRow (rowIndex, row) = do
        let cells = concat
                [ renderCell rowIndex col value
                | (col, value) <- zip [0..] row
                ]

        putStrLn $ "|" ++ cells ++ "|"

        when ((rowIndex + 1) `mod` 3 == 0) $
            putStrLn "+-------+-------+-------+"

    renderCell rowIndex col value =
        let content = maybe "." show value
            isSelected = (rowIndex, col) `elem` selected
        in if isSelected
            then "{" ++ content ++ "}"
            else " " ++ content ++ " "


isComplete :: Board -> Bool
isComplete = all (all (/= Nothing))


preservesClues :: Board -> Board -> Bool
preservesClues original solved =
    and
        [ case originalValue of
            Nothing -> True
            Just number -> solvedValue == Just number
        | (originalRow, solvedRow) <- zip original solved
        , (originalValue, solvedValue) <- zip originalRow solvedRow
        ]


boardChecksum :: Board -> Int
boardChecksum =
    sum . map (sum . map (maybe 0 id))
