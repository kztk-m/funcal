module Experiments.Util where

import System.CPUTime 
import System.IO 

import Control.DeepSeq

speedTest f =         
  do startTime <- getCPUTime 
     print $ rnf f 
     endTime <- getCPUTime 
     let elapsed = (fromIntegral $ endTime - startTime) / 10^9 
     putStrLn $ "# Elapsed: " ++ show elapsed ++ " ms"
     return elapsed 
