module Language.FUnCAL.Graph where 

import Control.DeepSeq 
import Data.Maybe (fromJust)


import Debug.Trace

import qualified Data.Map as M (empty, insert, lookup, fromListWith,toList)
import qualified Data.Set as S

import Text.PrettyPrint.HughesPJ

data Edge  a = Eps    -- ^ epsilon edge
             | Lab a  -- ^ normal edge 
               deriving (Eq,Ord)
                        
-- instance Eq a => Eq (Edge a) where 
--   Eps == Eps = True
--   (Lab a) == (Lab b) = a == b 
--   _ == _ = False
               
               
instance NFData  a => NFData (Edge a) where 
  rnf Eps     = ()
  rnf (Lab a) = rnf a 

-- | Edge-labeled rooted graphs 
data Graph a = Graph { vertices :: [Int]
                     , edges :: [(Int,Edge a,Int)]
                     , root :: Int }

instance Show a => Show (Edge a) where 
    show Eps     = "..."
    show (Lab a) = show a 

instance Show a => Show (Graph a) where 
    show (Graph vs' es r) 
        = render $ doc
      where
        vs = S.toList $ S.fromList (vs') `S.intersection`
               (S.fromList $ r:concatMap (\(s,_,d) -> [s,d]) es)
        doc = hsep [text "R:", 
                  nest 4 (text $ show r)] $$
              hsep [text "V:",
                  nest 4 $ sep (punctuate comma $ map (text.show) vs)] $$
              hsep [text "E:",
                  nest 4 $ sep (punctuate comma $ map pprEdge $ es)]
        pprEdge (s,Eps,d) = 
            text (show s) <+> text "--->" <+> text (show d) 
        pprEdge (s,Lab a,d) = 
          text (show s) <+> text "--[" <+> text (show a) <+> text "]->" <+> text (show d)
        
        -- "R: " ++ show r ++ "\n" ++
        -- "V: " ++ show vs ++ "\n" ++
        -- "E: " ++ show es ++ "\n" 


instance NFData a => NFData (Graph a) where 
  rnf (Graph vs es r) = rnf vs `seq` rnf es `seq` rnf r 

uncalString :: Graph String -> String 
uncalString (Graph vs es r) =
  -- to avoid bug in UnCAL we unfold a root once.
  render $ (goTs (fromJust $ lookup r eM)) <> text " @ cycle((" $$ go eM <> text "))"
  where    
    eM = M.toList $ M.fromListWith (++) $ [(v,[]) | v <- vs] ++ [ (s,[(e,d)]) | (s,e,d) <- es ]
    n i = text ("&xx"++show i)
    go []     = empty 
    go [e]    = goEach e 
    go (e:es) = goEach e <> comma $$ go es 
    goEach (x,ts) = n x <> text" := " <> goTs ts 
    goTs ts = braces $ hsep $ punctuate comma (map f ts)
      where
        f (Eps, x)  = n x 
        f (Lab l,x) = text l <+> colon <+> n x 
    
dotString :: Graph String -> String 
dotString (Graph vs es r) = 
    render $ text "digraph \"g\" {" $$  
             nest 4 (text "node [shape = \"ellipse\"]") $$
             nest 4 root $$ 
             nest 4 nodes $$
             nest 4 edges $$
             text "}"
    where
      root  = text (show $ show r) <> brackets (text" label = \"{&}\\n\\N\" ")
      nodes = 
          vcat [ text (show $ show v) <>
                      brackets (text" label = \"\\N\" ") | v <- vs,  v /= r]
      edges = 
          vcat [ text (show $ show v) <> text" -> " <>
                   text (show $ show u)  <+>
                      brackets (text" label = " <> text (show l) <> text" ") | (v,Lab l,u) <- es ]
            
simplify = reduce . eliminateEps 

eliminateEps :: Graph a -> Graph a 
eliminateEps graph = -- trace (show epsFrom) $ 
  graph { edges = concatMap (\(s,e,d) -> addPath [s] e d [] []) nonEps }
  where
    nonEps       = [ (s,Lab a,d) | (s,Lab a,d) <- edges graph ]
    epsFrom      = M.fromListWith (++) [ (d,[s]) | (s,Eps,d) <- edges graph ]
    addPath [] e d looked trav = trav
    addPath (v:qs) e d looked trav 
      | v `elem` looked = addPath qs e d looked trav
      | otherwise =
          case M.lookup v epsFrom of
            Nothing     -> addPath qs e d (v:looked) ((v,e,d):trav)
            Just ws     -> addPath (ws++qs) e d (v:looked) ((v,e,d):trav)

reduce :: Graph a -> Graph a 
reduce graph =
  let (vs',es') = go [root graph] S.empty [] 
  in   graph { vertices = S.toList vs', edges = reverse es' }
  where
    gmap = M.fromListWith (++) $ map (\(s,e,v) -> (s,[(e,v)])) (edges graph)
    go [] vs es  = (vs,es)
    go (q:qs) vs es 
      | q `S.member` vs = go qs vs es
      | otherwise   = 
        case M.lookup q gmap of
          Nothing  -> go qs (S.insert q vs) es
          Just evs ->
            go (map snd evs ++ qs) (S.insert q vs) ([ (q,e,d) | (e,d) <- evs ] ++ es)
