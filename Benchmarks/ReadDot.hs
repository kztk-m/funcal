import Language.FUnCAL
import Language.FUnCAL.Graph 
import Data.Time.Clock 

import Data.List (delete)

import qualified Data.IntMap as IM

a2d_xc = foldG (\a r ->
                 if a == StringID "a" then consG (StringID "d") r
                 else if a == StringID "c" then return r
                      else                      consG a r) 

p200 = Graph 0 vec
  where
    vs  = [0..200]
    vec = IM.fromAscList [ (v, map (LabTo $ StringID "a") (delete v vs)) | v <- vs ]

main = do
  start <- getCurrentTime  
  d <- toGraph' =<< a2d_xc =<< fromGraph p200 -- =<< fromDotFile "./Experiments/uncal/db/p200.dot"
  print (vertexSize d, edgeSize d)
  end   <- getCurrentTime 
  putStrLn $ "Reading dot takes: " ++ show (diffUTCTime end start)
