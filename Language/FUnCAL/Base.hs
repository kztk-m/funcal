{-# LANGUAGE GADTs, Rank2Types, TypeOperators, MultiParamTypeClasses, 
             FunctionalDependencies, KindSignatures, FlexibleInstances,
             UndecidableInstances, ScopedTypeVariables, BangPatterns,
             NoMonomorphismRestriction, IncoherentInstances  #-}

module Language.FUnCAL.Base ( Memo, MemoT(..), runMemo, runMemoT, G, Memoizable
                            , empG, consG, unionG, unionsG
                            , gfixG, gparaG, paraG
                            , toGraph, toGraph', fromGraph, isEmptyG ) where 

import Data.IORef 
import Data.Unique 

import qualified Data.Map as M
import qualified Data.Set as S 

import Control.Monad 
import Control.Monad.Identity 
import Control.Monad.Writer 

import System.IO.Unsafe 

import Language.FUnCAL.Graph 

-- | Oh, IO ...
newtype Memo a = Memo (IO a) 

instance Functor Memo where
    fmap f (Memo a) = Memo (fmap f a)

instance Monad Memo where 
    return x = Memo $ return x 
    {-# INLINE (>>=) #-}
    (Memo x) >>= f = Memo $ x >>= (unMemo . f)
        where
          unMemo (Memo y) = y 

runMemo :: Memo a -> a 
runMemo (Memo r) = unsafePerformIO r

-- | Looks dangerous but safe, because we only use IO for memoization. 

{-# SPECIALIZE trans :: Monoid w => Memo (Writer w a) -> Writer w (Memo a) #-}
{-# SPECIALIZE trans :: Memo (Identity a) -> Identity (Memo a) #-}
trans :: Monad m => Memo (m a) -> m (Memo a) 
trans (Memo x) = 
    unsafePerformIO $ do y <- x 
                         return $ (y >>= (return . Memo . return))

newtype MemoT m a = MemoT (m (Memo a)) 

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

class (Monad m, Functor m) => Memoizable m where 
    newRef   :: a -> m (IORef a)
    writeRef :: IORef a -> a -> m ()
    readRef  :: IORef a -> m a 
    newUniq  :: m Unique 

instance Memoizable Memo where 
    newRef r     = Memo $ newIORef r
    writeRef r v = Memo $ writeIORef r v  
    readRef r    = Memo $ readIORef r 
    newUniq      = Memo $ newUnique 

instance (Monad m, Functor m) => Memoizable (MemoT m) where 
    newRef r     = MemoT $ return $ newRef r
    writeRef r v = MemoT $ return $ writeRef r v 
    readRef r    = MemoT $ return $ readRef r 
    newUniq      = MemoT $ return $ newUniq 

type Loc a = IORef a 
    
data G a = GUnion (G a) (G a)
             | GCons  a (G a)
             | GEmp   
             | GRef !Unique (Loc (G a))

instance Show a => Show (Memo (G a)) where 
    show x = show $ runMemo $ x >>= toGraph 

instance Show a => Show (Memo [G a]) where 
    show x = unlines $ map show $ runMemo $ x >>= mapM toGraph 

instance Show a => Show (Memo (Graph a)) where 
    show x = show $ runMemo $ x 

instance Show a => Show (G a) where 
    show = show . runMemo . toGraph 

{-# SPECIALIZE empG :: Memo (G a) #-} 
{-# INLINABLE empG #-}
empG :: Memoizable m => m (G a) 
empG = return $ GEmp 

{-# INLINE consG' #-}
consG' :: Memoizable m => a -> G a -> m (G a) 
consG' a g = return $ GCons a g 

{-# SPECIALIZE consG :: a -> Memo (G a) -> Memo (G a) #-}
consG :: Memoizable m => a -> m (G a) -> m (G a) 
consG a x = do { g <- x ; consG' a g }

{-# INLINE unionG' #-}
unionG' :: Memoizable m => G a -> G a -> m (G a) 
unionG' g1 g2 = return $ GUnion g1 g2 

{-# SPECIALIZE unionG :: Memo (G a) -> Memo (G a) -> Memo (G a) #-}
unionG :: Memoizable m => m (G a) -> m (G a) -> m (G a) 
unionG x y = do { g1 <- x; g2 <- y; unionG' g1 g2 }

{-# INLINE unionsG #-}
unionsG :: Memoizable m => [ m (G a) ] -> m (G a) 
unionsG xs = foldr unionG empG xs 

{-# SPECIALIZE gfixG :: Int -> ([G a] -> Memo [G a]) -> Memo [G a] #-}
gfixG :: Memoizable m => Int -> ([G a] -> m [G a]) -> m [G a]
gfixG !n f = do { xs <- mapM (\_ -> init) [1..n] 
                ; rs <- f xs 
                ; sequence_ $ zipWith assign xs rs 
                ; return xs }
    where
      init = do { r <- newRef GEmp
                ; u <- newUniq 
                ; return $ GRef u r }
      assign (GRef _ r) g = writeRef r g 

{-# SPECIALIZE resolve :: Unique -> IORef (G a) -> Memo (G a) #-}
resolve :: Memoizable m => Unique -> IORef (G a) -> m (G a) 
resolve u ref = do { memo <- newRef (S.singleton u)
                   ; go ref memo False }
    where 
      go r memo b =
          do { v <- readRef r
             ; case v of 
                 GRef u k -> 
                     do { tb <- readRef memo 
                        ; if S.member u tb then
                              writeRef ref GEmp >> return GEmp 
                          else
                              do { writeRef memo (S.insert u tb)
                                 ; go k memo True }}
                 g ->
                     do { when b (writeRef ref g)
                        ; return g }}
                    
{-# SPECIALIZE gparaG :: Int -> (a -> G a -> [G a] -> Memo [G a]) 
                         -> G a -> Memo [G a] #-}
gparaG :: Memoizable m => 
          Int -> (a -> G a -> [G a] -> m [G a]) -> 
                G a -> m [G a]
gparaG !n f arg = do { m <- newRef M.empty 
                     ; go arg m}
    where
      init = do { r <- newRef GEmp
                ; u <- newUniq
                ; return $ GRef u r }
      assign (GRef _ r) g = writeRef r g 
      go v memo = 
          case v of 
            GEmp  -> mapM (\_ -> empG) [1..n]
            GCons a g -> 
                do { r <- go g memo 
                   ; f a g r }
            GUnion g1 g2 -> 
                do { r1 <- go g1 memo 
                   ; r2 <- go g2 memo 
                   ; sequence $ zipWith unionG' r1 r2 }
            GRef uid r -> 
                do { tb <- readRef memo
                   ; case M.lookup uid tb of 
                       Just ws -> return ws 
                       Nothing ->
                           do { ws <- mapM (\_ -> init) [1..n]
                              ; writeRef memo (M.insert uid ws tb)
                              ; v  <- resolve uid r -- readRef r 
                              ; rs <- go v memo 
                              ; sequence_ $ zipWith assign ws rs 
                              ; return $ ws }}

{-# SPECIALIZE paraG :: (a -> G a -> G a -> Memo (G a)) -> G a -> Memo (G a) #-}
paraG :: Memoizable m => 
          (a -> G a -> G a -> m (G a)) -> 
              G a -> m (G a)
paraG f arg = do { m <- newRef M.empty 
                 ; go arg m}
    where
      init = do { r <- newRef GEmp
                ; u <- newUniq
                ; return $ GRef u r }
      assign (GRef _ r) g = writeRef r g 
      go v memo = 
          case v of 
            GEmp  -> return GEmp 
            GCons a g -> 
                do { r <- go g memo 
                   ; f a g r }
            GUnion g1 g2 -> 
                unionG (go g1 memo) (go g2 memo) 
            GRef uid r -> 
                do { tb <- readRef memo
                   ; case M.lookup uid tb of 
                       Just w -> return w
                       Nothing ->
                           do { w <- init 
                              ; writeRef memo (M.insert uid w tb)
                              ; v <- resolve uid r -- readRef r 
                              ; r <- go v memo
                              ; assign w r
                              ; return w }}

{-# SPECIALIZE isEmptyG :: (Monad m, Functor m) => G a -> MemoT m Bool #-}
{-# SPECIALIZE isEmptyG :: G a -> Memo Bool #-}
isEmptyG :: Memoizable m => G a -> m Bool 
isEmptyG v = do { memo <- newRef S.empty 
                ; go memo v }
    where
      go memo v = case v of 
                    GEmp      -> return True 
                    GCons _ _ -> return True
                    GUnion g1 g2 -> 
                        do { b1 <- go memo g1 
                           ; b2 <- go memo g2 
                           ; return $ b1 && b2 }
                    GRef uid r ->
                        do { tb <- readRef memo 
                           ; if S.member uid tb then 
                                 return True 
                             else 
                                 do { writeRef memo (S.insert uid tb)
                                    ; v' <- resolve uid r 
                                    ; go memo v' }}
                    


{-# SPECIALIZE toGraph' :: G a -> Memo (Graph a) #-}
{-# SPECIALIZE toGraph' :: (Monad m, Functor m) => G a -> MemoT m (Graph a) #-}
toGraph' :: Memoizable m => G a -> m (Graph a)
toGraph' v = do { g <- toGraph v 
                 ; return $ reduce $ eliminateEps $ g }

{-# SPECIALIZE toGraph :: G a -> Memo (Graph a) #-}
{-# SPECIALIZE toGraph :: (Monad m, Functor m) => G a -> MemoT m (Graph a) #-}
toGraph :: Memoizable m => G a -> m (Graph a) 
toGraph v = do { memo      <- newRef M.empty 
                ; counter   <- newRef 1
                ; n         <- newNode counter 
                ; (vs,es,r,_) <- go n v counter memo [0] []
                ; return $ Graph vs es r }
    where
      newNode counter =
          do { i <- readRef counter 
             ; writeRef counter (i+1) 
             ; return i }
      go n v counter memo avs aes = 
          case v of 
            GEmp      -> return (avs, aes, 0, False) 
            GCons a g -> 
                do { n' <- newNode counter 
                   ; (vs,es,r,_) <- go n' g counter memo avs aes 
                   ; return $ (n:vs, (n,Lab a,r):es, n, True) }
            GUnion g1 g2 -> 
                do { n1 <- newNode counter 
                   ; n2 <- newNode counter 
                   ; (vs1,es1,r1,_) <- go n1 g1 counter memo avs aes 
                   ; (vs2,es2,r2,_) <- go n2 g2 counter memo vs1 es1 
                   ; return $ (n:vs2, (n,Eps,r1):(n,Eps,r2):es2,n, True)}
            GRef uid r ->
                do { tb <- readRef memo 
                   ; case M.lookup uid tb of 
                       Just n  -> return (avs,aes,n,False)
                       Nothing -> 
                           do { writeRef memo (M.insert uid n tb) 
                              ; v <- readRef r 
                              ; (vs,es,r,b) <- go n v counter memo avs aes 
                              ; return $ if b then (vs,es,r,b) else (n:vs,es,r,True) }}


{-# SPECIALIZE fromGraph :: Graph a -> Memo (G a) #-}
{-# SPECIALIZE fromGraph :: (Monad m, Functor m) => Graph a -> MemoT m (G a) #-}
fromGraph :: Memoizable m => Graph a -> m (G a) 
fromGraph graph' = 
    do { memo   <- newRef M.empty 
       ; go (root graph) memo 
       ; }
    where
      graph = eliminateEps graph' 
      gmap = M.fromListWith (++) $ map (\(s,e,v) -> (s,[(e,v)])) (edges graph)
      rmap = M.map ckRefOnce 
                $ M.fromListWith (++) $ map (\(s,e,v) -> (v,[s])) (edges graph)
             where ckRefOnce [_] = True
                   ckRefOnce _   = False 
      checkRefOnce v = case M.lookup v rmap of 
                         Nothing -> False
                         Just b  -> b 
      go v memo =
          do { tb <- readRef memo 
             ; case M.lookup v tb of 
                 Just (uid,ref)  -> 
                     return $ GRef uid ref 
                 Nothing -> case M.lookup v gmap of 
                              Nothing -> return GEmp -- (uniq, empref)
                              Just [] -> return GEmp -- (uniq, empref)
                              Just evs ->
                                  do { ref <- newRef GEmp 
                                     ; uid <- newUniq 
                                     ; writeRef memo (M.insert v (uid,ref) tb)
                                     ; gs <- mapM (\(Lab a,v) -> 
                                                       do g1 <- go v memo 
                                                          return (GCons a g1) 
                                                   ) evs 
                                     ; let g = foldr1 (\g1 g2 -> GUnion g1 g2) gs 
                                     ; writeRef ref g 
                                     ; return $ if checkRefOnce v then g else GRef uid ref 
                                     }}

                                   
                              
               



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