import Language.FUnCAL

import Data.Time.Clock 

a2d_xc = foldG (\a r ->
                 if a == StringID "a" then consG (StringID "d") r
                 else if a == StringID "c" then return r
                      else                      consG a r) 

main = do
  start <- getCurrentTime  
  d <- toGraph' =<< a2d_xc =<< fromGraph =<< fromDotFile "./Experiments/uncal/db/lat200.dot"
  print (vertexSize d, edgeSize d)
  end   <- getCurrentTime 
  putStrLn $ "Reading dot takes: " ++ show (diffUTCTime end start)
