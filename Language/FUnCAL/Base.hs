{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances,
             UndecidableInstances, BangPatterns, TypeFamilies, RankNTypes, 
             NoMonomorphismRestriction, IncoherentInstances, CPP  #-}

module Language.FUnCAL.Base ( Memo, MemoT(..), runMemo, runMemoT
                            , MemoStable, runMemoStable
                            , MemoST, runMemoST 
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

import Data.Coerce 

import System.IO.Unsafe 

import Language.FUnCAL.Graph

#ifdef __DEBUG__
import Debug.Trace 
#endif

import Data.List (transpose) 
import Control.Arrow (first)
import Data.STRef (STRef)
import Control.Monad.ST (ST)
import Data.STRef (writeSTRef)
import Data.STRef (newSTRef)
import Data.STRef (readSTRef)
import Data.STRef (modifySTRef')
import Control.Monad.ST (runST)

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
                         return (liftM (Memo . return) y)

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
        MemoT $ join $ liftM (liftM join . trans . liftM (unMemoT . f)) x
        where unMemoT (MemoT x) = x 


-- | A type class for memoized computation 
class (Monad m, Functor m) => Memoizable m where
  data MemoRef m a
  newRef   :: a -> m (MemoRef m a)
  writeRef :: MemoRef m a -> a -> m ()
  readRef  :: MemoRef m a -> m a 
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
  newtype MemoRef MemoStable a = MSIORef (IORef a)
  newRef x       = MemoStable $ \uref -> coerce $ newIORef x 

  writeRef ref !x = MemoStable $ \uref -> do
    writeIORef (coerce ref) x
    return ()

  readRef ref    = MemoStable $ \uref -> readIORef (coerce ref)

  newUniq        = MemoStable $ \uref -> do
    i <- atomicModifyIORef' uref $ \x -> let z = x+1 in (z,z)
    i `seq` return i
  

runMemoStable :: MemoStable a -> IO a
runMemoStable (MemoStable f) = newIORef 0 >>= f 

newtype MemoST s a = MemoST (STRef s Int -> ST s a)

instance Functor (MemoST s) where
  fmap f (MemoST k) = coerce (\x -> f <$> k x)

instance Applicative (MemoST s) where
  pure = return
  (<*>) = ap

instance Monad (MemoST s) where
  return x = MemoST (\ref -> return x)
  MemoST m >>= f = MemoST $ \ref -> do
    x <- m ref
    coerce (f x) ref 

instance Memoizable (MemoST s)  where
  newtype MemoRef (MemoST s) a = MemoSTRef (STRef s a)
  newRef x       = MemoST $ \uref -> coerce $ newSTRef x 

  writeRef ref !x = MemoST $ \uref -> do
    writeSTRef (coerce ref) x
    return ()

  readRef ref    = MemoST $ \uref -> readSTRef (coerce ref)

  newUniq        = MemoST $ \uref -> do
    modifySTRef' uref (+1)
    i <- readSTRef uref 
    i `seq` return i 

runMemoST :: (forall s. MemoST s a) -> a
runMemoST m = runST (newSTRef 0 >>= (let MemoST k = m in k)) 

                                                      
instance Memoizable IO where
  newtype MemoRef IO a = MemoIORef (IORef a)
  {-# INLINE newRef #-}
  newRef   = coerce . newIORef
  {-# INLINE writeRef #-}
  writeRef = writeIORef . coerce 
  {-# INLINE readRef #-}
  readRef  = readIORef . coerce 
  {-# INLINE newUniq #-}
  newUniq  = myNewUnique 

instance Memoizable Memo where
  newtype MemoRef Memo a = MemoMemoRef (IORef a) 

  {-# INLINE newRef #-}
  newRef r     = coerce $ newIORef r 
  {-# INLINE writeRef #-}
  writeRef r v = coerce $ writeIORef (coerce r) v  
  {-# INLINE readRef #-}
  readRef r    = Memo $ readIORef (coerce r)
  {-# INLINE newUniq #-}
  newUniq      = Memo myNewUnique 

myuniqRef :: IORef Int 
myuniqRef = unsafePerformIO $ newIORef 0 
{-# NOINLINE myuniqRef #-}

myNewUnique :: IO Int 
myNewUnique = do
  r <- atomicModifyIORef' myuniqRef $ \x -> let z = x+1 in (z,z)
  r `seq` return r  



instance (Monad m, Functor m) => Memoizable (MemoT m) where
  newtype MemoRef (MemoT m) a = MemoTIORef (IORef a)
  newRef r     = MemoT $ return $ coerce $ newIORef r
  writeRef r v = MemoT $ return $ Memo $ writeIORef (coerce r) v 
  readRef r    = MemoT $ return $ Memo $ readIORef (coerce r)
  newUniq      = MemoT $ return newUniq 

data Loc m a = Loc {-# UNPACK #-} !Int !(MemoRef m a) 

locID :: Loc m a -> Int
locID (Loc i _) = i 
             
data Thunk m a = Suspended (m a)
               | Evaluated !a 

data G m a = GEmp 
           | GCons  a !(G m a)
           | GUnion   !(G m a)   !(G m a)
           | GUnions  ![G m a]
           | GRef     !(Loc m (Thunk m (G m a)))
             -- ^ Strict union; this would be useful when the the number 
             --   of graphs for union is fixed in a transformation.
             --   Invariant: the length of the list is >= 3.


{-# INLINE newLoc #-}
newLoc :: Memoizable m => a -> m (Loc m a)
newLoc a = do
  r <- newRef a
  u <- newUniq
  return $ Loc u r

{-# INLINE readLoc #-}
readLoc :: Memoizable m => Loc m a -> m a
readLoc (Loc _ r) = 
  readRef r

{-# INLINE writeLoc #-}
writeLoc :: Memoizable m => Loc m a -> a -> m ()
writeLoc (Loc u r) = writeRef r 

class Dump a where
  dump :: a -> IO ()
  dumpList :: [a] -> IO ()
  dumpList = foldr (\a r -> dump a >> putStrLn "" >> r) (return ())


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
    showList x s = unlines (map show x) ++ s 

instance Show a => Show (G IO a) where
  show x = show $ unsafePerformIO $ asTerm x 
  showList x s = unlines (map show x) ++ s 

instance Show a => Show (MemoStable (G MemoStable a)) where
  show x = show $ unsafePerformIO $ runMemoStable $ asTerm =<< x
  showList x s = unlines (map show x) ++ s 



{-# INLINABLE empG #-}
empG :: Memoizable m => m (G m a)
empG = return GEmp 

{-# INLINABLE end #-}
end :: Memoizable m => m (G m a)
end = empG 

{-# SPECIALIZE consG :: a -> G Memo a -> Memo (G Memo a) #-}
{-# SPECIALIZE consG :: a -> G IO a -> IO (G IO a) #-}
{-# SPECIALIZE consG :: a -> G (MemoST s) a -> MemoST s (G (MemoST s) a) #-}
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

{-# INLINABLE (<:>) #-}
a <:> m = m >>= consG a 

infixr 5 <:> 

instance Memoizable m => Monoid (m (G m a)) where
  mempty  = return GEmp
  mappend mx my = do
    x <- mx
    y <- my
    unionG x y 

-- | Edge-set union 
{-# INLINABLE unionG #-}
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
{-# SPECIALIZE unionsG :: [ G IO a ] -> IO (G IO a) #-}
{-# SPECIALIZE unionsG :: [ G (MemoST s) a ] -> MemoST s (G (MemoST s) a) #-}
unionsG :: Memoizable m => [ G m a ] -> m (G m a)
unionsG []    = empG 
unionsG [x]   = return x 
unionsG [x,y] = unionG x y 
unionsG xs  = GRef <$> newLoc (Evaluated $ GUnions xs)

{-# INLINE initValue #-}
initValue :: Memoizable m => m (G m a)
initValue = GRef <$> newLoc (Evaluated GEmp)

{-# INLINE assignValue #-}
assignValue :: Memoizable m => G m a -> m (G m a) -> m ()
assignValue (GRef loc) g = writeLoc loc (Suspended g)

-- | Mutual recursive definition of graphs to construct cyclic graphs
{-# SPECIALIZE gfixG :: Int -> ([G Memo a] -> Memo [G Memo a])
                        -> Memo [G Memo a] #-}
{-# SPECIALIZE gfixG :: Int -> ([G IO a] -> IO [G IO a]) -> IO [G IO a] #-}
{-# SPECIALIZE gfixG :: Int -> ([G (MemoST s) a] -> MemoST s [G (MemoST s) a])
                        -> MemoST s [G (MemoST s) a] #-}
gfixG :: Memoizable m => Int -> ([G m a] -> m [G m a])
                         -> m [G m a]
gfixG !n f = do
  xs <- mapM (const initValue) [1..n]
  let m = f xs 
  zipWithM_ assignValue xs $ 
    map (\i -> do { x <- m ; return $ x !! i }) [0..n-1]
  return xs
  

-- | A specialized version of `gfixG`
{-# SPECIALIZE fixG :: (G Memo a -> Memo (G Memo a))
                       -> Memo (G Memo a) #-}
{-# SPECIALIZE fixG :: (G IO a -> IO (G IO a)) -> IO (G IO a) #-}
{-# SPECIALIZE fixG :: (G (MemoST s) a -> MemoST s (G (MemoST s) a)) -> MemoST s (G (MemoST s) a) #-}
fixG :: Memoizable m => (G m a -> m (G m a)) -> m (G m a)
fixG f = do
  x <- initValue
  assignValue x (f x)
  return x 

{-
call-by-need variable dereference 
-}
{-# SPECIALIZE readLocUpdate ::
                  Loc Memo (Thunk Memo (G Memo a)) -> Memo (G Memo a) #-}
{-# SPECIALIZE readLocUpdate ::
                  Loc IO (Thunk IO (G IO a)) -> IO (G IO a) #-}
{-# SPECIALIZE readLocUpdate ::
                  Loc (MemoST s) (Thunk (MemoST s) (G (MemoST s) a)) -> MemoST s (G (MemoST s) a) #-}
readLocUpdate :: Memoizable m => Loc m (Thunk m (G m a)) -> m (G m a)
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
                      
{-# SPECIALIZE
  gparaG :: Int -> (a -> G Memo a -> [G Memo a] -> Memo [G Memo a]) ->
            G Memo a -> Memo [G Memo a]
 #-}
{-# SPECIALIZE
  gparaG :: Int -> (a -> G IO a -> [G IO a] -> IO [G IO a]) ->
            G IO a -> IO [G IO a]
 #-}
{-# SPECIALIZE
  gparaG :: Int -> (a -> G (MemoST s) a -> [G (MemoST s) a] -> MemoST s [G (MemoST s) a]) ->
            G (MemoST s) a -> MemoST s [G (MemoST s) a]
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
            zipWithM_ assignValue ws $
              map (\i -> do { rs <- resultsM; return $ rs !! i }) [0..(n-1)]
            return ws

        where
          showR ws = "[" ++ go ws ++ "]"
            where
              go []         = ""
              go [GRef loc] = show (locID loc)
              go (GRef loc:ws) = show (locID loc) ++ "," ++ go ws
            

-- | A specialized version of `gparaG1 
paraG :: Memoizable m => 
         (a -> G m a -> G m a -> m (G m a))
             -> G m a -> m (G m a)
paraG f arg = head <$> gparaG 1 (\l g r -> (:[]) <$> f l g (head r)) arg 


-- | Checks if a graph has at least one edge or not.
{-# SPECIALIZE isEmptyG :: G Memo a -> Memo Bool #-}
{-# SPECIALIZE isEmptyG :: G IO a -> IO Bool #-}
{-# SPECIALIZE isEmptyG :: G (MemoST s) a -> MemoST s Bool #-}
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
          
-- | A version of `toGraph` to obtain epsilon-free graphs 
{-# SPECIALIZE toGraph' :: G Memo a -> Memo (Graph a) #-}
{-# SPECIALIZE toGraph' :: G IO a -> IO (Graph a) #-}
{-# SPECIALIZE toGraph' :: G (MemoST s) a -> MemoST s (Graph a) #-}
toGraph' :: Memoizable m => G m a -> m (Graph a)
toGraph' m = reduce . eliminateEps <$> toGraph m


-- | Converts internal repretation `G` to `Graph`. 
{-# SPECIALIZE toGraph :: G Memo a -> Memo (Graph a) #-}
{-# SPECIALIZE toGraph :: G IO a -> IO (Graph a) #-}
{-# SPECIALIZE toGraph :: G (MemoST s) a -> MemoST s (Graph a) #-}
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
            return (IM.insertWith (++) n [EpsTo r1, EpsTo r2] eMap2, n, True)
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
                  return (IM.insertWith (++) n [ EpsTo r | r <- roots ] eMap', n, True)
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
            return ((LInt key, r):es, TLoc (LInt key))
        }
      
      go v memo aes = 
        case v of 
          GEmp      -> return (aes, TEmp) 
          GCons a x -> do 
            (es,r) <- go x memo aes 
            return (es, TCons a r)
          GUnion x y -> do 
            (es1,r1) <- go x memo aes 
            (es2,r2) <- go y memo es1 
            return (es2, TUnion r1 r2)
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
{-# SPECIALIZE fromGraph :: Graph a -> IO (G IO a) #-}
{-# SPECIALIZE fromGraph :: Graph a -> MemoST s (G (MemoST s) a) #-}
fromGraph :: Memoizable m => Graph a -> m (G m a) 
fromGraph graph' = do 
  memo   <- newRef IM.empty 
  go root memo 
    where
      Graph root eMap = eliminateEps graph' 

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

