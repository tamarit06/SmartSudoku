module Main (main) where

import Harness (runSuites)
import StructureTests (structureSuites)
import SolverTests (solverSuites)
import LogicTests (logicSuites)
import EvaluationTests (evaluationSuites)


main :: IO ()
main =
    runSuites
        ( structureSuites
            ++ solverSuites
            ++ logicSuites
            ++ evaluationSuites
        )