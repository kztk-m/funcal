{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances,
             UndecidableInstances, BangPatterns, FunctionalDependencies, 
             NoMonomorphismRestriction, IncoherentInstances, CPP  #-}

module Language.FUnCAL.Base ( Memo, MemoT(..), runMemo, runMemoT
                            , MemoStable, runMemoStable 
                            , G, Memoizable
                            , end, consG, (<:>), unionG, unionsG
                            , gfixG, fixG, gparaG, paraG -- gparaGM, paraGM
                            , toGraph, toGraph', asTerm, Repl, fromGraph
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

#ifdef __DEBUG__
import Debug.Trace 
#endif

import Data.List (transpose) 
import qualified Data.Vector as V
import Control.Arrow (first)

debug :: String -> a -> a 
#ifdef __DEBUG__
debug = trace
#else
debug s = id
#endif 



-- | A monad for memoization 
newtype Memo a = Memo (IO a) --  Oh, IO ...

instance Functor Memo where
    fmap f (Memo a) = Memo (fmap f a)

instance Applicative Memo where
  pure  = return
  (<*>) = ap 

instance Monad Memo where 
    {-# INLINE return #-}
    return x = Memo $ return x 
    {-# INLINE (>>=) #-}
    (Memo x) >>= f = Memo $ x >>= (unMemo . f)
        where
          unMemo (Memo y) = y 

-- | Execution of a memoized computation by `Memo`
runMemo :: Memo a -> IO a 
runMemo (Memo r) = r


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
runMemoT :: Functor m => MemoT m a -> m (IO a)
runMemoT (MemoT r) = fmap runMemo r 

instance Functor m => Functor (MemoT m) where 
    fmap f (MemoT x) = MemoT $ fmap (fmap f) x 

instance Monad (MemoT Identity) where 
    return x = MemoT $ return $ return x 
    MemoT (Identity x) >>= f = MemoT $ Identity $ 
                                  x >>= ( runIdentity . unMemoT . f )
        where unMemoT (MemoT x) = x

instance Monad m => Applicative (MemoT m) where
  pure   = return 
  (<*>)  = ap 

              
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

newtype MemoStable a = MemoStable (IORef Int -> IO a)

instance Functor MemoStable where
  fmap f (MemoStable k) = MemoStable (\x -> f <$> k x)

instance Applicative MemoStable where
  pure = return
  (<*>) = ap

instance Monad MemoStable where
  return x = MemoStable (\ref -> return x)
  MemoStable m >>= f = MemoStable $ \ref -> do
    x <- m ref
    let MemoStable r = f x in r ref 
    
    
instance Memoizable MemoStable where
  newRef x       = MemoStable $ \uref -> do
    r <- newIORef x
    return r
  writeRef ref !x = MemoStable $ \uref -> do
    writeIORef ref x
    return ()
  readRef ref    = MemoStable $ \uref -> do
    r <- readIORef ref
    return r
  newUniq        = MemoStable $ \uref -> do
    i <- atomicModifyIORef' uref $ \x -> let z = x+1 in (z,z)
    i `seq` return i
  

  -- \(!ref) -> do 
  --   r 
  --   r `seq` return r

runMemoStable :: MemoStable a -> IO a
runMemoStable (MemoStable f) = do
  x <- newIORef 0 
  r <- f x
  return r
                                                      
instance Memoizable IO where
  newRef   = newIORef
  writeRef = writeIORef
  readRef  = readIORef
  newUniq  = myNewUnique 

instance Memoizable Memo where 
    {-# INLINE newRef #-}
    newRef r     = Memo $ newIORef r
    {-# INLINE writeRef #-}
    writeRef r v = Memo $ writeIORef r v  
    {-# INLINE readRef #-}
    readRef r    = Memo $ readIORef r 
    {-# INLINE newUniq #-}
    newUniq      = Memo $ myNewUnique 

myuniqRef :: IORef Int 
myuniqRef = unsafePerformIO $ newIORef 0 
{-# NOINLINE myuniqRef #-}

myNewUnique :: IO Int 
myNewUnique = do
  r <- atomicModifyIORef' myuniqRef $ \x -> let z = x+1 in (z,z)
  r `seq` return r  



instance (Monad m, Functor m) => Memoizable (MemoT m) where 
    newRef r     = MemoT $ return $ newRef r
    writeRef r v = MemoT $ return $ writeRef r v 
    readRef r    = MemoT $ return $ readRef r 
    newUniq      = MemoT $ return $ newUniq 

data Loc a = Loc {-# UNPACK #-} !Int (IORef a) 

locID :: Loc a -> Int
locID (Loc i _) = i 
             
-- -- | Internal representation of graphs. 
-- data G m a 
--     = GEmp   
--     | GCons   {-# UNPACK #-}  !Int a !(Loc (LazyG m a))
--     | GUnion  {-# UNPACK #-}  !Int   !(Loc (LazyG m a)) !(Loc (LazyG m a))
--     | GRef    {-# UNPACK #-}  !Int   !(Loc (LazyG m a))
--     | GUnions {-# UNPACK #-}  !Int   ![(Loc (LazyG m a))] 
--              -- ^ Strict union; this would be useful when the the number 
--              --   of graphs for union is fixed in a transformation.
--              --   Invariant: the length of the list is >= 3.

data Thunk m a = Suspended (m a)
               | Evaluated a 

data G m a = GEmp 
           | GCons  a !(G m a)
           | GUnion   !(G m a)   !(G m a)
           | GUnions  ![(G m a)]
           | GRef     !(Loc (Thunk m (G m a)))
             -- ^ Strict union; this would be useful when the the number 
             --   of graphs for union is fixed in a transformation.
             --   Invariant: the length of the list is >= 3.

newLoc :: Memoizable m => a -> m (Loc a)
newLoc a = do
  r <- newRef a
  u <- newUniq
  return $ Loc u r

readLoc :: Memoizable m => Loc a -> m a
readLoc (Loc _ r) = do
  readRef r

writeLoc :: Memoizable m => Loc a -> a -> m ()
writeLoc (Loc u r) a = do
  writeRef r a 

class Dump a where
  dump :: a -> IO ()
  dumpList :: [a] -> IO ()
  dumpList [] = return () 
  dumpList (a:x) =
    dump a >> putStrLn "" >> dumpList x

instance Dump a => Dump [a] where
  dump = dumpList 

instance Show a => Dump (G Memo a) where
  dump x = do
    e <- runMemo $ asTerm x
    print e

instance Show a => Dump (G IO a) where
  dump x = do
    e <- asTerm x
    print e

instance Show a => Dump (G MemoStable a) where
  dump x = do
    e <- runMemoStable $ asTerm x
    print e    

instance Show a => Show (Memo a) where 
    show x = show $ unsafePerformIO $ runMemo x 

instance Show a => Show (G Memo a) where 
    show x = show $ unsafePerformIO $ runMemo $ asTerm x
    showList x s = (unlines $ map show x) ++ s 

instance Show a => Show (G IO a) where
  show x = show $ unsafePerformIO $ asTerm x 
  showList x s = (unlines $ map show x) ++ s 

instance Show a => Show (MemoStable (G MemoStable a)) where
  show x = show $ unsafePerformIO $ runMemoStable $ asTerm =<< x
  showList x s = (unlines $ map show x) ++ s 



{-# SPECIALIZE empG :: Memo (G Memo a) #-}
empG :: Memoizable m => m (G m a)
empG = return GEmp 

{-# INLINE end #-}
end :: Memoizable m => m (G m a)
end = empG 

{-# SPECIALIZE consG :: a -> G Memo a -> Memo (G Memo a) #-}
consG :: Memoizable m => a -> G m a -> m (G m a)
consG a x = GRef <$> newLoc (Evaluated $ GCons a x)


consGUS :: Memoizable m => a -> G m a -> m (G m a)
consGUS a x = return $ GCons a x


{-# RULES
"consG/consG"     forall a b x. consG a x >>= consG   b = consGUS a x >>= consG b
"consGUS/consG"    forall a b x. consG a x >>= consGUS b = consGUS a x >>= consGUS b
"consG/unionG"    forall a x y. unionG x y >>= consG a  = unionGUS x y >>= consG a
"consUS/unionG"   forall a x y. unionG x y >>= consGUS a = unionGUS x y >>= consGUS a
"mconcat1/consG" forall a x. mconcat [consG a x] = consG a x
"mconcat2/consG" forall a b x y. mconcat [consG a x, consG b y]
                                 = mconcat [consGUS a x, consGUS b y]
"mconcat3/consG" forall a b c x y z. mconcat [consG a x, consG b y, consG c z]
                                 = mconcat [consGUS a x, consGUS b y, consGUS c z]
"mappend/consG-left"  forall a x y. mappend (consG a x) y = 
                                      mappend (consGUS a x) y
"mappend/consG-right" forall b x y. mappend x (consG b y) =
                                      mappend x (consGUS b y)
  #-}


            -- do { r <- newRef x 
  --              ; u <- newUniq 
  --              ; return $ GCons u a r }

{-# INLINE (<:>) #-}
a <:> m = m >>= consG a 

infixr 5 <:> 

instance Memoizable m => Monoid (m (G m a)) where
  mempty  = return GEmp
  mappend mx my = do
    x <- mx
    y <- my
    unionG x y 

-- | Edge-set union 
{-# SPECIALIZE unionG :: G Memo a -> G Memo a -> Memo (G Memo a) #-}
unionG :: Memoizable m => G m a -> G m a -> m (G m a)
unionG x y = GRef <$> newLoc (Evaluated $ GUnion x y)

unionGUS :: Memoizable m => G m a -> G m a -> m (G m a)
unionGUS x y = return $ GUnion x y 

-- unionG g1 g2 = do { r1 <- newRef g1 
--                   ; r2 <- newRef g2
--                   ; u <- newUniq 
--                   ; return $  GUnion u r1 r2 }

-- | List-version of `unionG`
{-# SPECIALIZE unionsG :: [ G Memo a ] -> Memo (G Memo a) #-}
unionsG :: Memoizable m => [ G m a ] -> m (G m a)
unionsG []    = empG 
unionsG [x]   = return x 
unionsG [x,y] = unionG x y 
unionsG xs  = GRef <$> newLoc (Evaluated $ GUnions xs)
  -- do { rs <- mapM newRef xs
  --                ; u  <- newUniq 
  --                ; return $ GUnions u rs }



-- unionsG :: Memoizable m => [ LazyG m a ] -> LazyG m a 
-- unionsG []  = empG 
-- unionsG [x] = x
-- unionsG (x:xs) = unionG x (unionsG xs)

-- {-# SPECIALIZE initValue :: Memo (G Memo a) #-}
{-# INLINE initValue #-}
initValue :: Memoizable m => m (G m a)
initValue = GRef <$> newLoc (Evaluated GEmp)
  -- do { r <- newRef empG 
  --              ; u <- newUniq 
  --              ; return $ GRef u r }

-- {-# SPECIALIZE assignValue :: G Memo a -> LazyG Memo a -> Memo () #-}
{-# INLINE assignValue #-}
assignValue :: Memoizable m => G m a -> m (G m a) -> m ()
assignValue (GRef loc) g = writeLoc loc (Suspended g)

-- | Mutual recursive definition of graphs to construct cyclic graphs
{-# SPECIALIZE gfixG :: Int -> ([G Memo a] -> Memo [G Memo a])
                        -> Memo [G Memo a] #-}      
gfixG :: Memoizable m => Int -> ([G m a] -> m [G m a])
                         -> m [G m a]
gfixG !n f = do
  xs <- mapM (const initValue) [1..n]
--  rs <- f xs
--  sequence_ $ zipWith assignValue xs (map return rs)
  let m = f xs 
  sequence $ zipWith assignValue xs $ 
    map (\i -> do { x <- m ; return $ x !! i }) [0..n-1]
  return $ xs
  
-- gfixG !n f = do { xs <- mapM (\_ -> initValue) [1..n]
--                 ; rs <- f (return $ map return xs)
--                 ; sequence_ $ zipWith assignValue xs rs 
--                 ; return $ map return xs }

-- | A specialized version of `gfixG`
{-# SPECIALIZE fixG :: (G Memo a -> Memo (G Memo a))
                       -> Memo (G Memo a) #-}
fixG :: Memoizable m => (G m a -> m (G m a)) -> m (G m a)
fixG f = do
  x <- initValue
  assignValue x (f x)
  return x 

{-
call-by-need variable dereference 
-}
readLocUpdate :: Memoizable m => Loc (Thunk m (G m a)) -> m (G m a)
readLocUpdate loc = go loc S.empty
  where
    go loc proced
      | S.member (locID loc) proced = do
        writeLoc loc (Evaluated GEmp)
        return GEmp
      | otherwise = do 
        t <- readLoc loc
        (v, b)  <- case t of
          Suspended m -> do 
            v <- m
            return (v, True)
          Evaluated v -> 
            return (v, False) 
        case v of
          GRef loc' -> do 
            v <- go loc' (S.insert (locID loc) proced)
            writeLoc loc (Evaluated v)
            return v 
          gg -> do 
            when b $ writeLoc loc (Evaluated gg)
            return gg

                
      

-- {-# SPECIALIZE readRefUpdate :: IORef (LazyG Memo a) -> LazyG Memo a #-}
-- readRefUpdate :: Memoizable m => IORef (LazyG m a) -> LazyG m a 
-- readRefUpdate ref = go ref S.empty 
--     where 
--       go ref tb = 
--           do { m <- readRef ref 
--              ; v <- m 
--              ; case v of 
--                  GRef u r -> 
--                      if S.member u tb then 
--                          do { writeRef ref (return GEmp) 
--                             ; return GEmp }
--                      else
--                          go r (S.insert u tb) 
--                  g -> 
--                      do { writeRef ref (return g) 
--                         ; return g }}
-- --     do { m <- readRef ref  
-- --        ; v <- m 
-- --        ; v' <- case v of 
-- -- --                 GRef u r -> resolve u r
-- --                  _        -> return v 
-- --        ; writeRef ref (return v') 
-- --        ; return v' }

{-# SPECIALIZE
  gparaG :: Int -> (a -> G Memo a -> [G Memo a] -> Memo [G Memo a]) ->
            G Memo a -> Memo [G Memo a]
 #-}
gparaG :: Memoizable m =>
          Int -> (a -> G m a -> [G m a] -> m [G m a]) ->
          G m a -> m [G m a]
gparaG !n f arg = do
  memo <- newRef IM.empty
  go memo arg
    where
      go memo v =
        case v of
          GEmp      -> mapM (const empG) [1..n]
          GCons a x ->
            go memo x >>= f a x
          GUnion x y -> do 
            x' <- go memo x 
            y' <- go memo y 
            zipWithM unionG x' y'
          GUnions xs -> do
            xs' <- mapM (go memo) xs
            mapM unionsG $ transpose xs'
          GRef loc -> goLoc memo loc 

      goLoc memo loc = do
        let key = locID loc 
        tb <- readRef memo
        case IM.lookup key tb of
          Just ws ->
            debug ("Lookup succeeds: " ++ show key ++ " -> " ++ showR ws) $
            return ws
          Nothing -> do 
            ws <- mapM (const initValue) [1..n]
            writeRef memo (IM.insert key ws tb)
            debug ("Inserted entry:  " ++ show key ++ " -> " ++ showR ws) $ return ()
            let resultsM = readLocUpdate loc >>= go memo
            zipWithM assignValue ws $
              map (\i -> do { rs <- resultsM; return $ rs !! i }) [0..(n-1)]
            return $ ws

        where
          showR ws = "[" ++ go ws ++ "]"
            where
              go []         = ""
              go [GRef loc] = show (locID loc)
              go (GRef loc:ws) = show (locID loc) ++ "," ++ go ws
            

-- -- | Paramorphism-like computation on graphs 
-- {-# SPECIALIZE 
--        gparaG :: Int -> (a -> LazyG Memo a -> Memo [LazyG Memo a] -> Memo [LazyG Memo a])
--                          -> LazyG Memo a -> Memo [LazyG Memo a] #-}
-- gparaG :: Memoizable m => 
--           Int -> (a -> LazyG m a -> m [LazyG m a] -> m [LazyG m a]) -> 
--                 LazyG m a -> m [LazyG m a]
-- gparaG !n f arg = 
--     do { m <- newRef IM.empty; v <- arg; go v m}
--     where
--       goRef r memo = do { v <- readRefUpdate r; go v memo }
--       memoize u memo g = 
--           do { tb <- readRef memo 
--              ; case IM.lookup u tb of 
--                  Just ws -> return (map return ws)
--                  Nothing -> 
--                      do { ws <- mapM (\_ -> initValue) [1..n]
--                         ; writeRef memo (IM.insert u ws tb)
--                         ; rs <- g 
--                         ; sequence_ $ zipWith assignValue ws rs 
--                         ; return $ map return ws }}
--       go v memo = 
--           case v of 
--             GEmp  -> return $ map (\_ -> empG) [1..n]
--             GCons u a r ->                 
--                 memoize u memo $ 
--                    f a (readRefUpdate r) (goRef r memo)
--             GUnion u g1 g2 -> 
--                 memoize u memo $ 
--                   do { r1 <- goRef g1 memo 
--                      ; r2 <- goRef g2 memo 
--                      ; return $ zipWith unionG r1 r2 }
--             GUnions u rs ->
--                 memoize u memo $ 
--                   do { gss <- mapM (\r -> goRef r memo) rs 
--                      ; return $ map unionsG $ transpose gss }
--             GRef u r -> goRef r memo 
--                    -- do { v <- resolve u r 
--                    --    ; go v memo }

-- | A specialized version of `gparaG1 
paraG :: Memoizable m => 
         (a -> G m a -> G m a -> m (G m a))
             -> G m a -> m (G m a)
paraG f arg = head <$> gparaG 1 (\l g r -> fmap (:[]) $ f l g (head r)) arg 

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
{-# SPECIALIZE isEmptyG :: G Memo a -> Memo Bool #-}
isEmptyG :: Memoizable m => G m a -> m Bool
isEmptyG v = do
  memo <- newRef IS.empty
  go memo v
    where
      go memo v = case v of
        GEmp       -> return True
        GCons _ _  -> return False
        GUnion x y ->
          liftM2 (&&) (go memo x) (go memo y)
        GUnions xs -> 
          and <$> mapM (go memo) xs
        GRef loc -> goLoc memo loc

      goLoc memo loc = do {
        ; let key = locID loc
        ; tb <- readRef memo
        ; if IS.member key tb then
            return True
          else do
            writeRef memo (IS.insert key tb)
            readLocUpdate loc >>= go memo }
          

-- {-# SPECIALIZE isEmptyG :: LazyG Memo a -> Memo Bool #-}
-- isEmptyG :: Memoizable m => LazyG m a -> m Bool 
-- isEmptyG m = do { memo <- newRef IS.empty 
--                 ; v <- m
--                 ; go v memo }
--     where
--       goRef r memo = do { v <- readRefUpdate r; go v memo }
--       memoize u memo g = 
--           do { tb <- readRef memo 
--              ; if IS.member u tb then 
--                    return True 
--                else 
--                    do { writeRef memo (IS.insert u tb) 
--                       ; g }}
--       go v memo = case v of 
--                     GEmp      -> return True 
--                     GCons u _ _ -> memoize u memo $ return False
--                     GUnion u g1 g2 -> 
--                         memoize u memo $ 
--                         do { b1 <- goRef g1 memo  
--                            ; b2 <- goRef g2 memo 
--                            ; return $ b1 && b2 }
--                     GUnions u rs -> 
--                         memoize u memo $ 
--                         do { bs <- mapM (\r -> goRef r memo) rs 
--                            ; return $ and bs }
--                     GRef u r -> goRef r memo 
--                                 -- do {  v' <- resolve u r 
--                                 --    ; go v' memo }

-- | A version of `toGraph` to obtain epsilon-free graphs 
{-# SPECIALIZE toGraph' :: G Memo a -> Memo (Graph a) #-}                    
toGraph' :: Memoizable m => G m a -> m (Graph a)
toGraph' m = reduce <$> eliminateEps <$> toGraph m


-- | Converts internal repretation `G` to `Graph`. 
{-# SPECIALIZE toGraph :: G Memo a -> Memo (Graph a) #-}
toGraph :: Memoizable m => G m a -> m (Graph a)
toGraph v = do
  memo <- newRef IM.empty
  counter <- newRef 0
  n <- newNode counter 
  (eMap, r, _) <- go n v counter memo (IM.fromList [(0,[]), (n,[])])
  return $ Graph r eMap

    where     
      newNode counter = do
        i <- readRef counter
        let j = i+1
        j `seq` writeRef counter j
        return j

      go n v counter memo eMap = 
        case v of
          GEmp ->
            return (eMap, 0, False)
          GCons a x -> do
            n' <- newNode counter
            (eMap', r, _) <- go n' x counter memo eMap
            return (IM.insertWith (++) n [LabTo a r] eMap', n, True)
          GUnion x y -> do
            n1 <- newNode counter 
            n2 <- newNode counter 
            (eMap1,r1,_) <- go n1 x counter memo eMap 
            (eMap2,r2,_) <- go n2 y counter memo eMap1
            return $ (IM.insertWith (++) n [EpsTo r1, EpsTo r2] eMap2, n, True)
          GUnions xs -> 
            let h []          eMap rs  = return (eMap,0:rs) 
                h [(n,x)]     eMap rs = do 
                  (eMap1,r1, _) <- go n x counter memo eMap
                  return (eMap1,r1:rs) 
                h ((n,x):nxs) eMap rs = do
                  (eMap1,r1, _) <- go n x counter memo eMap 
                  h nxs eMap1 (r1:rs) 
            in do ns <- mapM (\_ -> newNode counter) xs
                  (eMap',roots) <- h (zip ns xs) eMap [] 
                  return (IM.insertWith (++) n [ (EpsTo r) | r <- roots ] eMap', n, True)
          GRef loc -> goLoc n loc counter memo eMap

      goLoc n loc counter memo eMap = do
        let key = locID loc 
        tb <- readRef memo
        case IM.lookup key tb of
          Just n  -> return (eMap, n, True)
          Nothing -> do 
            writeRef memo (IM.insert key n tb)
            v <- readLocUpdate loc 
            (eMap, r, b) <- go n v counter memo eMap
            let eMap' = IM.insertWith (++) n [] eMap 
            return $ if b then (eMap, r, b) else (eMap', r, True)
            
            
        
  
-- toGraph :: Memoizable m => LazyG m a -> m (Graph a) 
-- toGraph m = do { memo      <- newRef IM.empty 
--                ; counter   <- newRef 1
--                ; n         <- newNode counter 
--                ; v <- m 
--                ; (vs,es,r,_) <- go n v counter memo [0] []
--                ; return $ Graph vs es r }
--     where
--       newNode counter =
--           do { i <- readRef counter 
--              ; writeRef counter (i+1) 
--              ; return i }
--       goRef n r counter memo avs aes = do { v <- readRefUpdate r
--                                           ; go n v counter memo avs aes }
--       memoize u memo avs aes n g =
--           do { tb <- readRef memo 
--              ; case IM.lookup u tb of 
--                  Just n  -> return (avs, aes, n, False) 
--                  Nothing -> -- trace (show tb) $ 
--                      do { writeRef memo (IM.insert u n tb)
--                         ; (vs,es,r,b) <- g 
--                         ; return $ if b then (vs,es,r,b) else (n:vs,es,r,True)}}
--       go n v counter memo avs aes = 
--           case v of 
--             GEmp      -> return (avs, aes, 0, False) 
--             GCons u a g -> 
--                 memoize u memo avs aes n $ 
--                 do { n' <- newNode counter 
--                    ; (vs,es,r,_) <- goRef n' g counter memo avs aes 
--                    ; return $ (n:vs, (n,Lab a,r):es, n, True) }
--             GUnion u g1 g2 -> 
--                 memoize u memo avs aes n $ 
--                 do { n1 <- newNode counter 
--                    ; n2 <- newNode counter 
--                    ; (vs1,es1,r1,_) <- goRef n1 g1 counter memo avs aes 
--                    ; (vs2,es2,r2,_) <- goRef n2 g2 counter memo vs1 es1 
--                    ; return $ (n:vs2, (n,Eps,r1):(n,Eps,r2):es2,n, True)}
--             GUnions u rs ->
--                 let h [] vs es rs   = return (vs,es,0:rs) 
--                     h [(n,g)] vs es rs = 
--                         do { (vs1,es1,r1,_) <- goRef n g counter memo vs es 
--                            ; return (vs1,es1,r1:rs) }
--                     h ((n,g):ngs) vs es rs =
--                         do { (vs1,es1,r1,_) <- goRef n g counter memo vs es 
--                            ; h ngs vs1 es1 (r1:rs) }
--                 in memoize u memo avs aes n $ 
--                    do { ns <- mapM (\_ -> newNode counter) rs 
--                       ; (vs,es,roots) <- h (zip ns rs) avs aes [] 
--                       ; return $ (n:vs, [ (n,Eps,r) | r <- roots ] ++ es, n, True )}
--             GRef u r -> goRef n r counter memo avs aes 

data TermRepl a = TEmp
                | TCons a (TermRepl a)
                | TUnion  (TermRepl a) (TermRepl a)
                | TUnions [TermRepl a]
                | TLoc    LInt 

type HeapRepl a = [(LInt, TermRepl a)]                  
                  
newtype LInt = LInt Int 

instance Show LInt where
  show (LInt 0) = "NULL"
  show (LInt x) = "@" ++ show x 

data Repl a = Repl (TermRepl a) (HeapRepl a)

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
  show (TLoc loc)   = show loc 

asTerm ::  Memoizable m => G m a -> m (Repl a) 
asTerm v = do
  memo    <- newRef IS.empty 
  (es,r)  <- go v memo []
  return $ Repl r es 
    where
      -- newNode counter =
      --     do { i <- readRef counter 
      --        ; writeRef counter (i+1) 
      --        ; return $ LInt i }
      -- goRef n r counter memo avs aes = do { v <- readRefUpdate r
      --                                     ; go n v counter memo avs aes }
      -- memoize u memo avs aes n g =
      --     do { tb <- readRef memo 
      --        ; case IM.lookup u tb of 
      --            Just n  -> return (avs, aes, n, False) 
      --            Nothing -> -- trace (show tb) $ 
      --                do { writeRef memo (IM.insert u n tb)
      --                   ; (vs,es,r,b) <- g 
      --                   ; return $ if b then (vs,es,r,b) else (n:vs,es,r,True)}}
      goLoc loc memo aes = do {
        ; let key = locID loc
        ; tb <- readRef memo
        ; if IS.member key tb then 
            return (aes, TLoc (LInt key))
          else do 
            writeRef memo (IS.insert key tb)
            v <- readLocUpdate loc
            (es, r) <- go v memo aes
            return $ ((LInt key, r):es, TLoc (LInt key))
        }
      
      go v memo aes = 
        case v of 
          GEmp      -> return (aes, TEmp) 
          GCons a x -> do 
            (es,r) <- go x memo aes 
            return $ (es, TCons a r)
          GUnion x y -> do 
            (es1,r1) <- go x memo aes 
            (es2,r2) <- go y memo es1 
            return $ (es2, TUnion r1 r2)
          GUnions xs ->
            let h []  es rs   = return (es, TEmp:rs) 
                h [x] es rs = do 
                  (es1,r1) <- go x memo es 
                  return (es1,r1:rs)
                h (x:xs) es rs = do 
                  (es1,r1)  <- go x memo es
                  (es2,rs') <- h  xs es rs 
                  return (es2, r1:rs')
            in do (es,roots) <- h xs aes [] 
                  return (es, TUnions roots)
          GRef loc -> goLoc loc memo aes 



-- | Inverse of `toGraph` (up to bisimilarity)
{-# SPECIALIZE fromGraph :: Graph a -> Memo (G Memo a) #-}
fromGraph :: Memoizable m => Graph a -> m (G m a) 
fromGraph graph' = do 
  memo   <- newRef IM.empty 
  go root memo 
    where
      Graph root eMap = eliminateEps graph' 
--      gmap = IM.fromListWith (++) $ map (\(s,e,v) -> (s,[(e,v)])) (edges graph)
      -- rmap = M.map ckRefOnce 
      --           $ M.fromListWith (++) $ map (\(s,e,v) -> (v,[s])) (edges graph)
      --        where ckRefOnce [_] = True
      --              ckRefOnce _   = False 
      -- checkRefOnce v = case M.lookup v rmap of 
      --                    Nothing -> False
      --                    Just b  -> b

      go n memo = do
        tb <- readRef memo
        case IM.lookup n tb of
          Just v -> return v
          Nothing ->
            case IM.lookup n eMap of
              Nothing -> return GEmp 
              Just [] -> return GEmp 
              Just us -> do
                loc <- newLoc (Evaluated GEmp)
                writeRef memo (IM.insert n (GRef loc) tb)
                writeLoc loc $ Suspended $ do 
                  vs <- mapM (\(LabTo a u) -> do
                                 r <- go u memo 
                                 return $ GCons a r) us
                  unionsG vs
                return $ GRef loc 
                
                 
      
      -- go v memo empref = 
      --     do { tb <- readRef memo 
      --        ; case IM.lookup v tb of 
      --            Just ref -> return ref
      --            Nothing ->
      --                case IM.lookup v gmap of 
      --                  Nothing  -> return empref 
      --                  Just []  -> return empref 
      --                  Just evs -> 
      --                      do { ref <- newRef (return GEmp)
      --                         ; writeRef memo (IM.insert v ref tb) 
      --                         ; g <- unionsG $ 
      --                                  map (\(Lab a,v1) -> 
      --                                           do r1 <- go v1 memo empref 
      --                                              u1 <- newUniq 
      --                                              return $ GCons u1 a r1) evs 
      --                         ; writeRef ref (return g)
      --                         ; return ref }}


{-
test1 = fmap head $ gfixG 1 (\[x] -> sequence [consG "A" x])


test2 = fmap head $ gfixG 3 $ 
             (\[x,y,z] -> sequence [ mconcat ["A" <:> (consG "B" z),
                                              "A" <:> (consG "A" z),
                                              "C" <:> return y],
                                     "C" <:> return y, 
                                     "A" <:> "B" <:> empG ])


test3 = fmap head $ gfixG 2 $ 
             (\[x,y] -> sequence [ mconcat [consG  "C" y],
                                   consG "C" y])


test4 = fmap head $ gfixG 3 (\[x,y,z] ->
              sequence [ mconcat [ "A" <:> (return y),
                                   "B" <:> (return y) ],
                         mconcat [ "A" <:> (return z), 
                                   "B" <:> (return z) ],
                         mconcat [ "A" <:> empG,
                                   "B" <:> empG ] ])

a2d_xc = gparaG 1 (\a _ [x] -> 
                       if a == "A" then 
                           sequence ["D" <:> (return x)]
                       else if a == "C" then 
                              return [x]
                            else
                              sequence [consG a x])
-}                             

