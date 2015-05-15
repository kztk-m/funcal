{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances,
             UndecidableInstances, BangPatterns,
             NoMonomorphismRestriction, IncoherentInstances  #-}

module Language.FUnCAL.Base ( Memo, MemoT(..), runMemo, runMemoT
                            , G, Memoizable, LazyG 
                            , empG, consG, unionG, unionsG
                            , gfixG, fixG, gparaG, paraG -- gparaGM, paraGM
                            , toGraph, toGraph', asTerm, TermRepl, Repl, fromGraph
                            , isEmptyG ) where 

import Data.IORef 
-- import Data.Unique 

import qualified Data.Map as M
import qualified Data.Set as S

import qualified Data.IntMap as IM
import qualified Data.IntSet as IS  

import Control.Monad 
import Control.Monad.Identity 
import Control.Monad.Writer 

import System.IO.Unsafe 

import Language.FUnCAL.Graph 
import Debug.Trace 

import Data.List (transpose) 

-- | A monad for memoization 
newtype Memo a = Memo (IO a) --  Oh, IO ...


instance Functor Memo where
    fmap f (Memo a) = Memo (fmap f a)

instance Monad Memo where 
    {-# INLINE return #-}
    return x = Memo $ return x 
    {-# INLINE (>>=) #-}
    (Memo x) >>= f = Memo $ x >>= (unMemo . f)
        where
          unMemo (Memo y) = y 

-- | Execution of a memoized computation by `Memo`
runMemo :: Memo a -> a 
runMemo (Memo r) = unsafePerformIO r

-- | Looks dangerous but safe, because we only use IO for memoization. 

{-# SPECIALIZE trans :: Monoid w => Memo (Writer w a) -> Writer w (Memo a) #-}
{-# SPECIALIZE trans :: Memo (Identity a) -> Identity (Memo a) #-}
trans :: Monad m => Memo (m a) -> m (Memo a) 
trans (Memo x) = 
    unsafePerformIO $ do y <- x 
                         return $ (y >>= (return . Memo . return))

-- | This is prepared for bidirectionalization. 
--   See <https://bitbucket.org/kztk/cheap-b18n>
newtype MemoT m a = MemoT (m (Memo a)) 

-- | `MemoT` version of `runMemo`
runMemoT :: Functor m => MemoT m a -> m a 
runMemoT (MemoT r) = fmap runMemo r 

instance Functor m => Functor (MemoT m) where 
    fmap f (MemoT x) = MemoT $ fmap (fmap f) x 

instance Monad (MemoT Identity) where 
    return x = MemoT $ return $ return x 
    MemoT (Identity x) >>= f = MemoT $ Identity $ 
                                  x >>= ( runIdentity . unMemoT . f )
        where unMemoT (MemoT x) = x

            
instance Monad m => Monad (MemoT m) where 
    return x = MemoT $ return $ return x 
    MemoT x >>= f = 
        MemoT $ join $ x >>= (return . fp join . trans . fp (unMemoT . f)) 
        where unMemoT (MemoT x) = x 
              fp f x = x >>= (return . f) 

-- | A type class for memoized computation 
class (Monad m, Functor m) => Memoizable m where 
    newRef   :: a -> m (IORef a)
    writeRef :: IORef a -> a -> m ()
    readRef  :: IORef a -> m a 
    newUniq  :: m Int 

myuniqRef :: IORef Int 
myuniqRef = unsafePerformIO $ newIORef 0 
{-# NOINLINE myuniqRef #-}

myNewUnique :: IO Int 
myNewUnique = do
  r <- atomicModifyIORef myuniqRef $ \x -> let z = x+1 in (z,z)
  r `seq` return r  

instance Memoizable Memo where 
    {-# INLINE newRef #-}
    newRef r     = Memo $ newIORef r
    {-# INLINE writeRef #-}
    writeRef r v = Memo $ writeIORef r v  
    {-# INLINE readRef #-}
    readRef r    = Memo $ readIORef r 
    {-# INLINE newUniq #-}
    newUniq      = Memo $ myNewUnique 

instance (Monad m, Functor m) => Memoizable (MemoT m) where 
    newRef r     = MemoT $ return $ newRef r
    writeRef r v = MemoT $ return $ writeRef r v 
    readRef r    = MemoT $ return $ readRef r 
    newUniq      = MemoT $ return $ newUniq 

type Loc a = IORef a 
    
-- | Internal representation of graphs. 
data G m a 
    = GEmp   
    | GCons   {-# UNPACK #-}  !Int a !(Loc (LazyG m a))
    | GUnion  {-# UNPACK #-}  !Int   !(Loc (LazyG m a)) !(Loc (LazyG m a))
    | GRef    {-# UNPACK #-}  !Int   !(Loc (LazyG m a))
    | GUnions {-# UNPACK #-}  !Int   ![(Loc (LazyG m a))] 
             -- ^ Strict union; this would be useful when the the number 
             --   of graphs for union is fixed in a transformation.
             --   Invariant: the length of the list is >= 3.

type LazyG m a = m (G m a)

instance Show a => Show (Memo a) where 
    show x = show $ runMemo x 

instance Show a => Show (G Memo a) where 
    show x = show $ runMemo $ toGraph (return x) 
    showList x s = (unlines $ map show x) ++ s 


{-# SPECIALIZE empG :: LazyG Memo a #-}
empG :: Memoizable m => LazyG m a 
empG = return $ GEmp 

{-# SPECIALIZE consG :: a -> LazyG Memo a -> LazyG Memo a #-}
consG :: Memoizable m => a -> LazyG m a -> LazyG m a 
consG a x = do { r <- newRef x 
               ; u <- newUniq 
               ; return $ GCons u a r }

-- | Edge-set union 
{-# SPECIALIZE unionG :: LazyG Memo a -> LazyG Memo a -> LazyG Memo a #-}
unionG :: Memoizable m => LazyG m a -> LazyG m a -> LazyG m a 
unionG g1 g2 = do { r1 <- newRef g1 
                  ; r2 <- newRef g2
                  ; u <- newUniq 
                  ; return $  GUnion u r1 r2 }

-- | List-version of `unionG`
{-# SPECIALIZE unionsG :: [ LazyG Memo a ] -> LazyG Memo a #-}
unionsG :: Memoizable m => [ LazyG m a ] -> LazyG m a 
unionsG []  = empG 
unionsG [x] = x 
unionsG [x,y] = unionG x y 
unionsG xs  = do { rs <- mapM newRef xs
                 ; u  <- newUniq 
                 ; return $ GUnions u rs }

-- unionsG :: Memoizable m => [ LazyG m a ] -> LazyG m a 
-- unionsG []  = empG 
-- unionsG [x] = x
-- unionsG (x:xs) = unionG x (unionsG xs)

-- {-# SPECIALIZE initValue :: Memo (G Memo a) #-}
{-# INLINE initValue #-}
initValue :: Memoizable m => m (G m a)
initValue = do { r <- newRef empG 
               ; u <- newUniq 
               ; return $ GRef u r }

-- {-# SPECIALIZE assignValue :: G Memo a -> LazyG Memo a -> Memo () #-}
{-# INLINE assignValue #-}
assignValue :: Memoizable m => G m a -> LazyG m a -> m ()
assignValue (GRef _ r) g = writeRef r g

-- | Mutual recursive definition of graphs to construct cyclic graphs
{-# SPECIALIZE gfixG :: Int -> (Memo [LazyG Memo a] -> Memo [LazyG Memo a])
                        -> Memo [LazyG Memo a] #-}      
gfixG :: Memoizable m => Int -> (m [LazyG m a] -> m [LazyG m a])
                         -> m [LazyG m a]
gfixG !n f = do { xs <- mapM (\_ -> initValue) [1..n]
                ; rs <- f (return $ map return xs)
                ; sequence_ $ zipWith assignValue xs rs 
                ; return $ map return xs }

-- | A specialized version of `gfixG`
{-# SPECIALIZE fixG :: (LazyG Memo a -> LazyG Memo a)
                       -> LazyG Memo a #-}
fixG :: Memoizable m => (LazyG m a -> LazyG m a) -> LazyG m a
fixG f = do { x <- initValue
            ; assignValue x (f $ return x)
            ; return $ x }

-- resolve :: Memoizable m => Unique -> IORef (LazyG m a) -> LazyG m a 
-- resolve u ref = go ref (S.singleton u) False
--     where
--       go r tb b = 
--           do { m <- readRef r 
--              ; v <- m 
--              ; case v of 
--                  GRef u k -> 
--                      if S.member u tb then 
--                          writeRef ref (return GEmp) >> return GEmp
--                      else 
--                          go k (S.insert u tb) True 
--                  g -> 
--                      do { when False (writeRef ref (return g))
--                         ; return g }}

{-# SPECIALIZE readRefUpdate :: IORef (LazyG Memo a) -> LazyG Memo a #-}
readRefUpdate :: Memoizable m => IORef (LazyG m a) -> LazyG m a 
readRefUpdate ref = go ref S.empty 
    where 
      go ref tb = 
          do { m <- readRef ref 
             ; v <- m 
             ; case v of 
                 GRef u r -> 
                     if S.member u tb then 
                         do { writeRef ref (return GEmp) 
                            ; return GEmp }
                     else
                         go r (S.insert u tb) 
                 g -> 
                     do { writeRef ref (return g) 
                        ; return g }}
--     do { m <- readRef ref  
--        ; v <- m 
--        ; v' <- case v of 
-- --                 GRef u r -> resolve u r
--                  _        -> return v 
--        ; writeRef ref (return v') 
--        ; return v' }

-- | Paramorphism-like computation on graphs 
{-# SPECIALIZE 
       gparaG :: Int -> (a -> LazyG Memo a -> Memo [LazyG Memo a] -> Memo [LazyG Memo a])
                         -> LazyG Memo a -> Memo [LazyG Memo a] #-}
gparaG :: Memoizable m => 
          Int -> (a -> LazyG m a -> m [LazyG m a] -> m [LazyG m a]) -> 
                LazyG m a -> m [LazyG m a]
gparaG !n f arg = 
    do { m <- newRef IM.empty; v <- arg; go v m}
    where
      goRef r memo = do { v <- readRefUpdate r; go v memo }
      memoize u memo g = 
          do { tb <- readRef memo 
             ; case IM.lookup u tb of 
                 Just ws -> return (map return ws)
                 Nothing -> 
                     do { ws <- mapM (\_ -> initValue) [1..n]
                        ; writeRef memo (IM.insert u ws tb)
                        ; rs <- g 
                        ; sequence_ $ zipWith assignValue ws rs 
                        ; return $ map return ws }}
      go v memo = 
          case v of 
            GEmp  -> return $ map (\_ -> empG) [1..n]
            GCons u a r ->                 
                memoize u memo $ 
                   f a (readRefUpdate r) (goRef r memo)
            GUnion u g1 g2 -> 
                memoize u memo $ 
                  do { r1 <- goRef g1 memo 
                     ; r2 <- goRef g2 memo 
                     ; return $ zipWith unionG r1 r2 }
            GUnions u rs ->
                memoize u memo $ 
                  do { gss <- mapM (\r -> goRef r memo) rs 
                     ; return $ map unionsG $ transpose gss }
            GRef u r -> goRef r memo 
                   -- do { v <- resolve u r 
                   --    ; go v memo }

-- | A specialized version of `gparaG1 
paraG :: Memoizable m => 
         (a -> LazyG m a -> LazyG m a -> LazyG m a)
             -> LazyG m a -> LazyG m a
paraG f arg = head =<< gparaG 1 (\l g r -> return [f l g (r >>= head)]) arg 

-- paraG f arg = 
--     do { m <- newRef M.empty; v <- arg; go v m}
--     where
--       goRef r memo = do { v <- readRefUpdate r; go v memo }
--       memoize u memo g = 
--           do { tb <- readRef memo 
--              ; case M.lookup u tb of 
--                  Just w -> return w
--                  Nothing -> 
--                      do { w <- initValue
--                         ; writeRef memo (M.insert u w tb)
--                         ; assignValue w g
--                         ; return w }}
--       go v memo = 
--           case v of 
--             GEmp  -> empG 
--             GCons u a r ->                 
--                 memoize u memo $ 
--                    f a (readRefUpdate r) (goRef r memo)
--             GUnion u g1 g2 -> 
--                 memoize u memo $ 
--                     unionG (goRef g1 memo) (goRef g2 memo) 
--             GRef u r -> goRef r memo 
--                    -- do { v <- resolve u r 
--                    --    ; go v memo }


-- | Checks if a graph has at least one edge or not. 
{-# SPECIALIZE isEmptyG :: LazyG Memo a -> Memo Bool #-}
isEmptyG :: Memoizable m => LazyG m a -> m Bool 
isEmptyG m = do { memo <- newRef IS.empty 
                ; v <- m
                ; go v memo }
    where
      goRef r memo = do { v <- readRefUpdate r; go v memo }
      memoize u memo g = 
          do { tb <- readRef memo 
             ; if IS.member u tb then 
                   return True 
               else 
                   do { writeRef memo (IS.insert u tb) 
                      ; g }}
      go v memo = case v of 
                    GEmp      -> return True 
                    GCons u _ _ -> memoize u memo $ return False
                    GUnion u g1 g2 -> 
                        memoize u memo $ 
                        do { b1 <- goRef g1 memo  
                           ; b2 <- goRef g2 memo 
                           ; return $ b1 && b2 }
                    GUnions u rs -> 
                        memoize u memo $ 
                        do { bs <- mapM (\r -> goRef r memo) rs 
                           ; return $ and bs }
                    GRef u r -> goRef r memo 
                                -- do {  v' <- resolve u r 
                                --    ; go v' memo }

-- | A version of `toGraph` to obtain epsilon-free graphs 
{-# SPECIALIZE toGraph' :: LazyG Memo a -> Memo (Graph a) #-}                    
toGraph' :: Memoizable m => LazyG m a -> m (Graph a)
toGraph' m = do { g <- toGraph m
                ; return $ reduce $ eliminateEps $ g }

-- | Converts internal repretation `G` to `Graph`. 
{-# SPECIALIZE toGraph :: LazyG Memo a -> Memo (Graph a) #-}
toGraph :: Memoizable m => LazyG m a -> m (Graph a) 
toGraph m = do { memo      <- newRef IM.empty 
               ; counter   <- newRef 1
               ; n         <- newNode counter 
               ; v <- m 
               ; (vs,es,r,_) <- go n v counter memo [0] []
               ; return $ Graph vs es r }
    where
      newNode counter =
          do { i <- readRef counter 
             ; writeRef counter (i+1) 
             ; return i }
      goRef n r counter memo avs aes = do { v <- readRefUpdate r
                                          ; go n v counter memo avs aes }
      memoize u memo avs aes n g =
          do { tb <- readRef memo 
             ; case IM.lookup u tb of 
                 Just n  -> return (avs, aes, n, False) 
                 Nothing -> -- trace (show tb) $ 
                     do { writeRef memo (IM.insert u n tb)
                        ; (vs,es,r,b) <- g 
                        ; return $ if b then (vs,es,r,b) else (n:vs,es,r,True)}}
      go n v counter memo avs aes = 
          case v of 
            GEmp      -> return (avs, aes, 0, False) 
            GCons u a g -> 
                memoize u memo avs aes n $ 
                do { n' <- newNode counter 
                   ; (vs,es,r,_) <- goRef n' g counter memo avs aes 
                   ; return $ (n:vs, (n,Lab a,r):es, n, True) }
            GUnion u g1 g2 -> 
                memoize u memo avs aes n $ 
                do { n1 <- newNode counter 
                   ; n2 <- newNode counter 
                   ; (vs1,es1,r1,_) <- goRef n1 g1 counter memo avs aes 
                   ; (vs2,es2,r2,_) <- goRef n2 g2 counter memo vs1 es1 
                   ; return $ (n:vs2, (n,Eps,r1):(n,Eps,r2):es2,n, True)}
            GUnions u rs ->
                let h [] vs es rs   = return (vs,es,0:rs) 
                    h [(n,g)] vs es rs = 
                        do { (vs1,es1,r1,_) <- goRef n g counter memo vs es 
                           ; return (vs1,es1,r1:rs) }
                    h ((n,g):ngs) vs es rs =
                        do { (vs1,es1,r1,_) <- goRef n g counter memo vs es 
                           ; h ngs vs1 es1 (r1:rs) }
                in memoize u memo avs aes n $ 
                   do { ns <- mapM (\_ -> newNode counter) rs 
                      ; (vs,es,roots) <- h (zip ns rs) avs aes [] 
                      ; return $ (n:vs, [ (n,Eps,r) | r <- roots ] ++ es, n, True )}
            GRef u r -> goRef n r counter memo avs aes 

data TermRepl a = TEmp
                | TCons a LInt
                | TUnion LInt LInt
                | TUnions [LInt]


type HeapRepl a = [(LInt, TermRepl a)]                  
                  
newtype LInt = LInt Int 

instance Show LInt where
  show (LInt 0) = "NULL"
  show (LInt x) = "l" ++ show x 

data Repl a = Repl LInt (HeapRepl a)

instance Show a => Show (Repl a) where
  show (Repl i hs) =
    "Root:\n"++
    "  " ++ show i ++ "\n" ++ 
    "Heap:\n"++
    concat [ "  " ++ show i ++ ": \t" ++ show t ++ "\n" |  (i,t) <- hs ]

instance Show a => Show (TermRepl a) where
  show (TEmp)  = "*"
  show (TCons a x)  = show a ++ " : " ++ show x
  show (TUnion x y) = show x ++ " U " ++ show y
  show (TUnions xs) = "U " ++ show xs 

asTerm ::  Memoizable m => LazyG m a -> m (Repl a) 
asTerm m = do
  { memo      <- newRef IM.empty 
  ; counter   <- newRef 1
  ; n         <- newNode counter 
  ; v <- m 
  ; (vs,es,r,_) <- go n v counter memo [LInt 0] []
  ; return $ Repl r es }
  where
      newNode counter =
          do { i <- readRef counter 
             ; writeRef counter (i+1) 
             ; return $ LInt i }
      goRef n r counter memo avs aes = do { v <- readRefUpdate r
                                          ; go n v counter memo avs aes }
      memoize u memo avs aes n g =
          do { tb <- readRef memo 
             ; case IM.lookup u tb of 
                 Just n  -> return (avs, aes, n, False) 
                 Nothing -> -- trace (show tb) $ 
                     do { writeRef memo (IM.insert u n tb)
                        ; (vs,es,r,b) <- g 
                        ; return $ if b then (vs,es,r,b) else (n:vs,es,r,True)}}
      go n v counter memo avs aes = 
          case v of 
            GEmp      -> return (avs, aes, LInt 0, False) 
            GCons u a g -> 
                memoize u memo avs aes n $ 
                do { n' <- newNode counter 
                   ; (vs,es,r,_) <- goRef n' g counter memo avs aes 
                   ; return $ (n:vs, (n, TCons a r):es, n, True) }
            GUnion u g1 g2 -> 
                memoize u memo avs aes n $ 
                do { n1 <- newNode counter 
                   ; n2 <- newNode counter 
                   ; (vs1,es1,r1,_) <- goRef n1 g1 counter memo avs aes 
                   ; (vs2,es2,r2,_) <- goRef n2 g2 counter memo vs1 es1 
                   ; return $ (n:vs2, (n, TUnion r1 r2):es2,n, True)}
            GUnions u rs ->
                let h [] vs es rs   = return (vs,es,LInt 0:rs) 
                    h [(n,g)] vs es rs = 
                        do { (vs1,es1,r1,_) <- goRef n g counter memo vs es 
                           ; return (vs1,es1,r1:rs) }
                    h ((n,g):ngs) vs es rs =
                        do { (vs1,es1,r1,_) <- goRef n g counter memo vs es 
                           ; h ngs vs1 es1 (r1:rs) }
                in memoize u memo avs aes n $ 
                   do { ns <- mapM (\_ -> newNode counter) rs 
                      ; (vs,es,roots) <- h (zip ns rs) avs aes [] 
                      ; return $ (n:vs, (n, TUnions roots):es, n, True )}
            GRef u r -> goRef n r counter memo avs aes 



-- | Inverse of `toGraph` (up to bisimilarity)
{-# SPECIALIZE fromGraph :: Graph a -> LazyG Memo a #-}
fromGraph :: Memoizable m => Graph a -> LazyG m a 
fromGraph graph' = 
    do { memo   <- newRef IM.empty 
       ; empref <- newRef (return GEmp)
       ; ref <- go (root graph) memo empref 
       ; v <- readRef ref
       ; v }
    where
      graph = eliminateEps graph' 
      gmap = IM.fromListWith (++) $ map (\(s,e,v) -> (s,[(e,v)])) (edges graph)
      -- rmap = M.map ckRefOnce 
      --           $ M.fromListWith (++) $ map (\(s,e,v) -> (v,[s])) (edges graph)
      --        where ckRefOnce [_] = True
      --              ckRefOnce _   = False 
      -- checkRefOnce v = case M.lookup v rmap of 
      --                    Nothing -> False
      --                    Just b  -> b 
      go v memo empref = 
          do { tb <- readRef memo 
             ; case IM.lookup v tb of 
                 Just ref -> return ref
                 Nothing ->
                     case IM.lookup v gmap of 
                       Nothing  -> return empref 
                       Just []  -> return empref 
                       Just evs -> 
                           do { ref <- newRef (return GEmp)
                              ; writeRef memo (IM.insert v ref tb) 
                              ; g <- unionsG $ 
                                       map (\(Lab a,v1) -> 
                                                do r1 <- go v1 memo empref 
                                                   u1 <- newUniq 
                                                   return $ GCons u1 a r1) evs 
                              ; writeRef ref (return g)
                              ; return ref }}



{-
test1 = fmap head $ gfixG 1 (\[x] -> sequence [consG "A" (return x)])

test2 = fmap head $ gfixG 3 $ 
             (\[x,y,z] -> sequence [ unionsG [consG "A" (consG "B" (return z)),
                                              consG "A" (consG "A" (return z)),
                                              consG "C" (return y)],
                                     consG "C" (return y), 
                                     consG "A" (consG "B" empG) ])

test3 = fmap head $ gfixG 1 (\[x] -> sequence [consG "C" (return x)])        

test4 = fmap head $ gfixG 3 (\[x,y,z] -> sequence [ unionsG [ consG "A" (return y),
                                                              consG "B" (return y) ],
                                                    unionsG [ consG "A" (return z), 
                                                              consG "B" (return z) ],
                                                    unionsG [ consG "A" empG,
                                                              consG "B" empG ] ])

a2d_xc = gparaG 1 (\a _ [x] -> 
                       if a == "A" then 
                           sequence [consG "D" (return x)]
                       else if a == "C" then 
                                sequence [return x]
                            else
                                sequence [consG a (return x)])
                             
-}
