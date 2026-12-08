module Main (main) where

import Harness (runSuites)
import StructureTests (structureSuites)
import SolverTests (solverSuites)
import LogicTests (logicSuites)
import EvaluationTests (evaluationSuites)
import IntelligentTests (intelligentSuites)
import OpportunitiesTests (opportunitiesSuites)
import MovesTests(movesSuites)


main :: IO ()
main =
    runSuites
        ( structureSuites
            ++ solverSuites
            ++ logicSuites
            ++ evaluationSuites
            ++ intelligentSuites
            ++ opportunitiesSuites
                ++ movesSuites
        
        )