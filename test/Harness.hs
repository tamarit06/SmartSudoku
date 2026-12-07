module Harness
    ( Result(..)
    , Test
    , Suite
    , check
    , checkEq
    , checkIO
    , checkEqIO
    , checkRight
    , checkRightIO
    , runSuites
    ) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM, unless)
import System.Exit (exitFailure)


data Result
    = Pass
    | Fail String

-- Una prueba tiene un nombre y una accion que da su resultado.
type Test = (String, IO Result)

-- Un grupo de pruebas con nombre.
type Suite = (String, [Test])


-- Prueba pura: pasa si la condicion es verdadera.
check :: String -> Bool -> Test
check name condition =
    (name, pure (fromBool condition))


-- Prueba pura: compara el valor esperado con el obtenido.
checkEq :: (Eq a, Show a) => String -> a -> a -> Test
checkEq name expected actual =
    (name, pure (compareValues expected actual))


-- Prueba con IO: pasa si la accion devuelve True.
checkIO :: String -> IO Bool -> Test
checkIO name action =
    (name, fromBool <$> action)


-- Prueba con IO: compara el valor esperado con el obtenido.
checkEqIO :: (Eq a, Show a) => String -> a -> IO a -> Test
checkEqIO name expected action =
    (name, compareValues expected <$> action)


-- Pasa si el valor es Right; si es Left, el mensaje es el fallo.
checkRight :: String -> Either String a -> Test
checkRight name value =
    (name, pure (either Fail (const Pass) value))


-- Igual que checkRight, pero dentro de IO.
checkRightIO :: String -> IO (Either String a) -> Test
checkRightIO name action =
    (name, either Fail (const Pass) <$> action)


fromBool :: Bool -> Result
fromBool True = Pass
fromBool False = Fail "la condicion es falsa"


compareValues :: (Eq a, Show a) => a -> a -> Result
compareValues expected actual
    | expected == actual = Pass
    | otherwise =
        Fail
            ( "esperado: " ++ show expected
                ++ "\n      obtenido: " ++ show actual
            )


-- Fuerza el resultado para que las excepciones salten dentro de try.
forceResult :: Result -> Result
forceResult result@(Fail message) = length message `seq` result
forceResult result = result


-- Ejecuta todos los grupos, imprime el resumen y sale con error
-- si alguna prueba falla.
runSuites :: [Suite] -> IO ()
runSuites suites = do
    counts <- forM suites runSuite

    let total = sum (map fst counts)
        failed = sum (map snd counts)

    putStrLn ""
    putStrLn (show total ++ " pruebas, " ++ show failed ++ " fallidas.")

    unless (failed == 0) exitFailure


runSuite :: Suite -> IO (Int, Int)
runSuite (suiteName, tests) = do
    putStrLn ("== " ++ suiteName ++ " ==")
    outcomes <- forM tests runTest
    pure (length outcomes, length (filter not outcomes))


-- Ejecuta una prueba; cualquier excepcion cuenta como fallo.
runTest :: Test -> IO Bool
runTest (name, action) = do
    outcome <- try (action >>= evaluate . forceResult)

    case outcome of
        Left exception -> do
            putStrLn ("  FALLA  " ++ name)
            putStrLn ("      excepcion: " ++ show (exception :: SomeException))
            pure False

        Right Pass -> do
            putStrLn ("  ok     " ++ name)
            pure True

        Right (Fail message) -> do
            putStrLn ("  FALLA  " ++ name)
            putStrLn ("      " ++ message)
            pure False