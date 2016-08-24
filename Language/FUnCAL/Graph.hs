{-# LANGUAGE DeriveFunctor, PatternGuards #-}

{- | Rooted, edge-labeled, graphs with epsilon edges. -}
module Language.FUnCAL.Graph (
  Edge(..), Graph(..), uncalString, dotString,
  fromDot, fromDotFile, simplify, eliminateEps, reduce,
  vertexSize, edgeSize 

                             ) where 

import Control.DeepSeq 
import Data.Maybe (fromJust)


-- import qualified Data.Vector as V 
-- import qualified Data.Vector.Mutable as MV
import qualified Data.IntMap as IM
import qualified Data.IntSet as IS 

import qualified Data.Map as M 

import Text.PrettyPrint.HughesPJ
import Debug.Trace

import qualified Language.FUnCAL.DotParser as Dot
import qualified Language.FUnCAL.DotSyntax as Dot 
import qualified Data.Graph   as HsGraph 

import Data.List (isPrefixOf)


import Control.Monad (mplus)
import Control.Monad.State (StateT, execStateT, get, put)
import System.IO (IOMode(..), hGetContents, readFile )

data Edge a = EpsTo   !Int
            | LabTo a !Int
            deriving Functor

              
instance NFData  a => NFData (Edge a) where 
  rnf (EpsTo i)   = () 
  rnf (LabTo a i) = rnf a 


data Graph a = Graph { root      :: Int,
                       adjMatrix :: IM.IntMap [Edge a] }     
             deriving Functor 

instance Show a => Show (Edge a) where 
    show (EpsTo i)   = "... " ++ show i 
    show (LabTo a i) = show a ++ " " ++ show i 

instance Show a => Show (Graph a) where 
    show (Graph r vec) = render $ doc
      where
        -- vs = S.toList $ S.fromList (vs') `S.intersection`
        --        (S.fromList $ r:concatMap (\(s,_,d) -> [s,d]) es)
        doc = hsep [text "R:", 
                  nest 4 (text $ show r)] $$
              -- hsep [text "V:",
              --     nest 4 $ sep (punctuate comma $ map (text.show) vs)] $$
              hsep [text "E:",
                  nest 4 $ sep (punctuate comma $ map pprEdges $ IM.toList vec )]
        pprEdges (s, es) =
          text (show s) <+> vcat (punctuate comma $ map pprEdge es)
        pprEdge (EpsTo d) = 
          text "--->" <+> text (show d) 
        pprEdge (LabTo a d) = 
          text "--[" <+> text (show a) <+> text "]->" <+> text (show d)
        
        -- "R: " ++ show r ++ "\n" ++
        -- "V: " ++ show vs ++ "\n" ++
        -- "E: " ++ show es ++ "\n" 


instance NFData a => NFData (Graph a) where 
  rnf (Graph r vec) = rnf vec `seq` rnf r 

-- | Generates a graph in UnCAL format 
uncalString :: Graph String -> String 
uncalString (Graph r vec) =
  -- to avoid bug in UnCAL we unfold a root once.
  render $ (goTs (fromJust $ lookup r eM)) <> text " @ cycle((" $$ go eM <> text "))"
  where    
--    eM = M.toList $ M.fromListWith (++) $ [(v,[]) | v <- vs] ++ [ (s,[(e,d)]) | (s,e,d) <- es ]
    eM = IM.toList $ vec 
    n i = text ("&xx"++show i)
    go []     = empty 
    go [e]    = goEach e 
    go (e:es) = goEach e <> comma $$ go es 
    goEach (s,outs) = n s <> text" := " <> goTs outs
    goTs ts = braces $ hsep $ punctuate comma (map f ts)
      where
        f (EpsTo x)   = n x 
        f (LabTo l x) = text l <+> colon <+> n x 
    
-- | Generates a graph in "dot" format 
dotString :: Graph String -> String 
dotString (Graph r vec) = 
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
                      brackets (text" label = \"\\N\" ")
               | v <- IM.keys vec,  v /= r]
      edges = 
          vcat [ text (show $ show v) <> text" -> " <>
                   text (show $ show u)  <+>
                      brackets (text" label = " <> text (show l) <> text " ")
               | (v,es) <- IM.toList vec, LabTo l u <- es ]


data D2GState = D2GState !(M.Map Dot.ID [(Maybe Dot.ID, Dot.ID)]) !(Maybe Dot.ID) !(Maybe Dot.ID)

fromDotFile :: String -> IO (Graph Dot.ID)
fromDotFile filepath =
  either fail return . fromDot =<< readFile filepath 
  
   
-- | Read a graph from a dot file. Currently subgraphs are not supported at all.   

fromDot :: String -> Either String (Graph Dot.ID)
fromDot str = fmap simplify $ do
  dot  <- Dot.parseDot str
  D2GState vmap firstNode_ markedNode_ <- execStateT (go dot) (D2GState M.empty Nothing Nothing)
  let (imap, firstNode, markedNode) =
        (IM.fromAscList $ map (\(k,es) -> (toI k, map dstToI es)) $ M.toList vmap,
         fmap toI firstNode_, fmap toI markedNode_)
        where
          k2kmap :: M.Map Dot.ID Int 
          k2kmap = M.fromAscList (zip (M.keys vmap) [0..])
          toI    = fromJust . flip M.lookup k2kmap
          dstToI (Nothing, k) = EpsTo (toI k)
          dstToI (Just  l, k) = LabTo l (toI k)
  let rootCand =
        case reverse $ HsGraph.stronglyConnComp [ (k,k, map dst es) | (k,es) <- IM.toList imap ] of
          HsGraph.AcyclicSCC k:_ -> Just k
          _                      -> markedNode `mplus` firstNode
  case rootCand of
    Nothing -> fail "No root candidate" 
    Just  k -> return $ Graph k imap 
  where
    dst (EpsTo k)   = k
    dst (LabTo _ k) = k

    getLabel :: [Dot.Attribute] -> Maybe Dot.ID 
    getLabel [] = Nothing
    getLabel (Dot.Attr k v:attrs) | Dot.IDString "label" <- k = Just v
    getLabel (_:attrs) = getLabel attrs

    isMarked :: Dot.ID -> Bool
    isMarked (Dot.IDString s) = "{&}" `isPrefixOf` s
    isMarked _                = False

    storeNode :: Dot.ID -> Bool ->
                 StateT D2GState (Either String) ()
    storeNode n b = do 
      D2GState vmap fn mn <- get
      let vmap' = M.insertWith (++) n [] vmap 
      let fn'   = fn `mplus` Just n 
      let mn'   = if b then Just n else mn
      put $ D2GState vmap' fn' mn'

    storeEdge :: Dot.ID -> Maybe Dot.ID -> Dot.ID ->
                 StateT D2GState (Either String) ()

    storeEdge n l m = do 
      storeNode n False
      storeNode m False
      D2GState vmap fn mn <- get
      let vmap' = M.insertWith (++) n [(l,m)] vmap 
      put $ D2GState vmap' fn mn
    
    go (Dot.Graph _ _ _ ss) = go' ss
    go' []     = return ()
    go' (s:ss) = goStmt s >> go' ss

    goStmt (Dot.NodeStatement (Dot.NodeID n _) attrs) =
      storeNode n (maybe False isMarked $ getLabel attrs) 

    goStmt (Dot.EdgeStatement o os attrs) = do 
      let l = getLabel attrs
      ns <- getNodes o
      mapM_ (\n -> goEdge l n os) ns

    goStmt _ = return () 
      
    getNodes (Dot.OfNode (Dot.NodeID n _)) = return [n]
    getNodes _                         = fail   "Subgraphs are not supported"

    goEdge l n []     = return () 
    goEdge l n (e:es) = 
      procEdge l n e >> goEdge l n es

    procEdge l n (Dot.DirectedEdge e) = do 
      ns <- getNodes e
      mapM_ (\m -> storeEdge n l m) ns
    procEdge l n (Dot.UnDirectedEdge e) = do 
      ns <- getNodes e
      mapM_ (\m -> storeEdge n l m >> storeEdge m l n) ns 
      
      
  
  
  
  

      
-- | Applies `elminateEps` and `reduce` in this order. 
simplify :: Graph a -> Graph a            
simplify = reduce . eliminateEps 

-- eliminateEps :: Graph a -> Graph a 
-- eliminateEps graph = -- trace (show epsFrom) $ 
--   graph { edges = concatMap (\(s,e,d) -> addPath [s] e d S.empty []) nonEps }
--   where
--     nonEps       = [ (s,Lab a,d) | (s,Lab a,d) <- edges graph ]
--     epsFrom      = M.fromListWith (++) [ (d,[s]) | (s,Eps,d) <- edges graph ]
--     addPath [] _ _ _ trav = trav
--     addPath (v:qs) e d looked trav 
--       | v `S.member` looked = addPath qs e d looked trav
--       | otherwise =
--           case M.lookup v epsFrom of
--             Nothing     -> addPath qs e d (S.insert v looked) ((v,e,d):trav)
--             Just ws     -> addPath (ws++qs) e d (S.insert v looked) ((v,e,d):trav)

eliminateEps :: Graph a -> Graph a
eliminateEps (Graph r vec) = 
  Graph r $ IM.fromListWith (++) $ 
    map (\(s,e,d) -> (s, [LabTo e d])) edges' 
  where
    nonEpsEdges =
      [ (s,a,d) | (s,es) <- IM.toList vec, (LabTo a d) <- es ]
    epsEdges =
      [ (s,d) | (s,es) <- IM.toList vec, (EpsTo d) <- es ]
    epsFrom = IM.fromListWith (++) [ (d,[s]) | (s,d) <- epsEdges ]

    addPath [] _ _ _ trav = trav
    addPath (v:qs) e d looked trav
      | v `IS.member` looked = addPath qs e d looked trav
      | otherwise =
        case IM.lookup v epsFrom of
          Nothing -> addPath qs e d (IS.insert v looked) ((v,e,d):trav)
          Just ws -> addPath (ws++qs) e d (IS.insert v looked) ((v,e,d):trav)
 
    edges' = concatMap (\(s,e,d) -> addPath [s] e d IS.empty []) nonEpsEdges


reduce :: Graph a -> Graph a
reduce (Graph r vec) = 
  let s = reachable [r] (IS.empty)
  in Graph r $ IM.filterWithKey (\k x -> IS.member k s) vec
  where
    reachable [] proced = proced
    reachable (q:qs) proced =
      if IS.member q proced then
        reachable qs proced
      else
        let ws = map dst $ maybe [] id $ IM.lookup q vec
        in reachable (ws++qs) (IS.insert q proced)

    dst (LabTo _ d) = d
    dst (EpsTo d)   = d 
    

vertexSize :: Graph a -> Int
vertexSize (Graph r vec) = IM.size vec

edgeSize :: Graph a -> Int
edgeSize (Graph r vec) = sum (map (length . snd) $ IM.toList vec)

-- reduce :: Graph a -> Graph a 
-- reduce graph =
--   let (vs',es') = go [root graph] S.empty [] 
--   in   graph { vertices = S.toList vs', edges = reverse es' }
--   where
--     gmap = M.fromListWith (++) $ map (\(s,e,v) -> (s,[(e,v)])) (edges graph)
--     go [] vs es  = (vs,es)
--     go (q:qs) vs es 
--       | q `S.member` vs = go qs vs es
--       | otherwise   = 
--         case M.lookup q gmap of
--           Nothing  -> go qs (S.insert q vs) es
--           Just evs ->
--             go (map snd evs ++ qs) (S.insert q vs) ([ (q,e,d) | (e,d) <- evs ] ++ es)
