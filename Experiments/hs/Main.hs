module Main where

import Language.FUnCAL
import Language.FUnCAL.Graph 
import Util

import System.CPUTime
import System.IO

import Control.DeepSeq

import qualified C2O 
import qualified Class2RDB
import qualified PIM2PSM

readFromDot :: String -> IO (G IO Label)
readFromDot filepath = do
  graph_ <- fromDotFile filepath 
  let graph = fmap f graph_ 
  putStrLn $ "Read graph: " ++ show (vertexSize graph, edgeSize graph) ++ " from " ++ filepath 
  fromGraph graph 
  where
    f (StringID s) = LString s
    f (IntID    s) = LInt $ fromIntegral s
    f _            = error "Unsupported" 

evalAll :: (NFData a, Memoizable m) => G m a -> m ()
evalAll g = do 
  b <- isEmptyG =<< elimAll g
  let x = rnf b
  seq x (return x)
  where
    elimAll = foldG (\a r -> deepseq a (return r))
    

qBench :: NFData a => String -> G IO a -> (IO (G IO a) -> IO (G IO a)) -> Int -> IO Double
qBench msg input query n = do
  putStrLn "----------------------------------------------------" 
  putStrLn msg
  putStrLn "Loading input" 
  speedTest $ evalAll input
  putStrLn "Executing transformations"
  speedTests (const $ evalAll =<< query (return input)) [1..n]


tests :: IO () 
tests = do
  c2o_db       <- readFromDot "../uncal/db/customers_.dot"
  class2rdb_db <- readFromDot "../uncal/db/class6.dot"
  pim2psm_db   <- readFromDot "../uncal/db/PIM_db1.dot"
  aseq_db      <- readFromDot "../uncal/db/aseq30000.dot"
  alat_db      <- readFromDot "../uncal/db/lat200.dot"
  complete_db  <- readFromDot "../uncal/db/p200.dot"
  sequence_ [ qBench "C2O"       c2o_db       C2O.q       10
            , qBench "Class2RDB" class2rdb_db Class2RDB.q 10
            , qBench "PIM2PSM"   pim2psm_db   PIM2PSM.q   10
            , qBench "S30k"      aseq_db      a2d_xc       5
            , qBench "M200"      alat_db      a2d_xc       5
            , qBench "c200"      complete_db  a2d_xc       5 ]

a2d_xc :: Memoizable m => m (G m Label) -> m (G m Label)
a2d_xc x = foldG (\a r -> if a == LString "a" then
                            LString "d" <:> return r
                          else
                            if a == LString "c" then
                              return r
                            else
                              a <:> return r
                 ) =<< x 
main :: IO () 
main = tests
