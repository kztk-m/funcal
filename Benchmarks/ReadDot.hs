import Language.FUnCAL

import Data.Time.Clock 

main = do
  start <- getCurrentTime  
  d <- fromDotFile "./Experiments/uncal/db/lat200.dot"
  print (vertexSize d, edgeSize d)
  end   <- getCurrentTime 
  putStrLn $ "Reading dot takes: " ++ show (diffUTCTime end start)
