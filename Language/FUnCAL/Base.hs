{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances,
             UndecidableInstances, BangPatterns, TypeFamilies, RankNTypes, 
             NoMonomorphismRestriction, IncoherentInstances, CPP  #-}
{-# LANGUAGE TypeApplications, ScopedTypeVariables #-}

module Language.FUnCAL.Base ( Memo, MemoT(..), runMemo, runMemoT
                            , MemoST, runMemoST 
                            , G, Memoizable
                            , end, consG, (<:>), unionG, unionsG
                            , gfixG, fixG, gparaG, paraG -- gparaGM, paraGM
                            , toGraph, asTerm, Repl, fromGraph
                            , isEmptyG ) where 

import Data.IORef 
-- import Data.Unique 

import qualified Data.Set as S

import qualified Data.IntMap as IM
import qualified Data.IntSet as IS  

import Control.Monad 
import Control.Monad.Identity 
import Control.Monad.Writer 

import Data.Coerce

import System.IO.Unsafe 

#ifdef __DEBUG__
import Debug.Trace 
#endif

import Control.Monad.ST (ST, runST)
import Data.List (foldl') 
import Data.STRef (STRef, modifySTRef', newSTRef, readSTRef, writeSTRef)

import Language.FUnCAL.Graph
import Language.FUnCAL.Shaped as Sh

import Data.Vector (Vector)
import qualified Data.Vector as V 

debug :: String -> a -> a 
#ifdef __DEBUG__
debug = trace
#else
debug _ = id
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
                         return (fmap (Memo . return) y)

-- | This is prepared for bidirectionalization. 
--   See <https://bitbucket.org/kztk/cheap-b18n>
newtype MemoT m a = MemoT (m (Memo a)) 

unMemoT :: MemoT m a -> m (Memo a)
unMemoT (MemoT m) = m 

-- | `MemoT` version of `runMemo`
runMemoT :: Functor m => MemoT m a -> m (IO a)
runMemoT (MemoT r) = fmap runMemo r 

instance Functor m => Functor (MemoT m) where 
    fmap f (MemoT x) = MemoT $ fmap (fmap f) x 

instance Monad (MemoT Identity) where 
    return x = MemoT $ return $ return x 
    MemoT (Identity x) >>= f = MemoT $ Identity $ 
                                  x >>= ( runIdentity . unMemoT . f )

instance Monad m => Applicative (MemoT m) where
  pure   = return 
  (<*>)  = ap 

              
instance Monad m => Monad (MemoT m) where 
    return x = MemoT $ return $ return x 
    MemoT x >>= f = 
        MemoT $ join $ fmap (fmap join . trans . fmap (unMemoT . f)) x


-- | A type class for memoized computation 
class (Monad m, Functor m) => Memoizable m where
  data MemoRef m a
  newRef   :: a -> m (MemoRef m a)
  writeRef :: MemoRef m a -> a -> m ()
  readRef  :: MemoRef m a -> m a 
  newUniq  :: m Int 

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
  newRef x       = MemoST $ \_ -> coerce $ newSTRef x 

  writeRef ref !x = MemoST $ \_ -> do
    writeSTRef (coerce ref) x
    return ()

  readRef ref    = MemoST $ \_ -> readSTRef (coerce ref)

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
  r <- atomicModifyIORef' myuniqRef $ \x -> let !z = x+1 in (z,z)
  r `seq` return r  



instance (Monad m, Functor m) => Memoizable (MemoT m) where
  newtype MemoRef (MemoT m) a = MemoTIORef (IORef a)
  newRef r     = MemoT $ return $ coerce $ newIORef r
  writeRef r v = MemoT $ return $ Memo $ writeIORef (coerce r) v 
  readRef r    = MemoT $ return $ Memo $ readIORef (coerce r)
  newUniq      = MemoT $ return newUniq 

data Loc m a = Loc {-# UNPACK #-} !Int !(MemoRef m a) 

instance Show (Loc m a) where
  show l = "@" ++ show (locID l)

locID :: Loc m a -> Int
locID (Loc i _) = i 
             
data Thunk m a = Suspended !(m a)
               | Evaluated !a 

data G m a = GEmp 
           | GCons  a !(G m a)
           | GUnion   !(G m a)   !(G m a)
           | GRef     !(Loc m (Thunk m (G m a)))



{-# INLINE newLoc #-}
newLoc :: Memoizable m => a -> m (Loc m a)
newLoc !a = do
  r <- newRef a
  u <- newUniq
  return $ Loc u r

{-# INLINE readLoc #-}
readLoc :: Memoizable m => Loc m a -> m a
readLoc (Loc _ r) = readRef r

{-# INLINE writeLoc #-}
writeLoc :: Memoizable m => Loc m a -> a -> m ()
writeLoc (Loc _ r) = (writeRef r $!)

-- Usual lazy evaluation 
{-# INLINE resolveLoc #-}
resolveLoc :: Memoizable m => Loc m (Thunk m a) -> m a
resolveLoc (Loc _ r) = do
  th <- readRef r
  case th of
    Evaluated v -> return v
    Suspended m   -> do
      v <- m
      writeRef r $! Evaluated v
      return v 
          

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

instance Show a => Show (Memo a) where 
    show x = show $ unsafePerformIO $ runMemo x 

instance Show a => Show (G Memo a) where 
    show x = show $ unsafePerformIO $ runMemo $ asTerm x
    showList x s = unlines (map show x) ++ s 

instance Show a => Show (G IO a) where
  show x = show $ unsafePerformIO $ asTerm x 
  showList x s = unlines (map show x) ++ s 

{-# INLINABLE[1] end #-}
end :: Memoizable m => m (G m a)
end = return GEmp 

{-# INLINE[1] consG #-}
{-# SPECIALIZE consG :: a -> G Memo a -> Memo (G Memo a) #-}
{-# SPECIALIZE consG :: a -> G IO a -> IO (G IO a) #-}
{-# SPECIALIZE consG :: a -> G (MemoST s) a -> MemoST s (G (MemoST s) a) #-}
consG :: Memoizable m => a -> G m a -> m (G m a)
consG a x = GRef <$> newLoc (Evaluated $ GCons a x)

{-# INLINABLE[1] consGUS #-}
consGUS :: Memoizable m => a -> G m a -> m (G m a)
consGUS a x = return $ GCons a x


{-# RULES
-- "consG/consG"     forall a b x. consG a x >>= consG   b = consGUS a x >>= consG b
-- "consGUS/consG"    forall a b x. consG a x >>= consGUS b = consGUS a x >>= consGUS b
-- "consG/unionG"    forall a x y. unionG x y >>= consG a  = unionGUS x y >>= consG a
-- "consUS/unionG"   forall a x y. unionG x y >>= consGUS a = unionGUS x y >>= consGUS a
"mconcat1/consG" forall a x. mconcat [consG a x] = consG a x
"mconcat2/consG" forall a b x y. mconcat [consG a x, consG b y]
                                 = mconcat [consGUS a x, consGUS b y]
"mconcat3/consG" forall a b c x y z. mconcat [consG a x, consG b y, consG c z]
                                 = mconcat [consGUS a x, consGUS b y, consGUS c z]
"mappend/consG-left"  forall a x y. mappend (consG a x) y = 
                                      mappend (consGUS a x) y
"mappend/consG-right" forall b x y. mappend x (consG b y) =
                                      mappend x (consGUS b y)
"consG/end"           forall a. end >>= consG a = consG a GEmp 
  #-}


            -- do { r <- newRef x 
  --              ; u <- newUniq 
  --              ; return $ GCons u a r }

{-# INLINABLE (<:>) #-}
a <:> m = m >>= consG a 

infixr 5 <:> 

instance Memoizable m => Monoid (m (G m a)) where
  mempty  = return GEmp
  {-# INLINABLE mempty #-}
  mappend mx my = do
    x <- mx
    y <- my
    unionG x y
  {-# INLINABLE mappend #-}

  mconcat = mconcatUS
  {-# INLINE[1] mconcat #-}

-- | Edge-set union 
{-# INLINABLE[1] unionG #-}
unionG :: Memoizable m => G m a -> G m a -> m (G m a)
unionG x y = GRef <$> newLoc (Evaluated $ gunion x y)

{-# INLINABLE gunion #-}
gunion GEmp y = y
gunion x GEmp = x
gunion x y    = GUnion x y 

unionGUS :: Memoizable m => G m a -> G m a -> m (G m a)
unionGUS x y = return $ gunion x y 

mconcatUS :: Memoizable m => [m (G m a)] -> m (G m a)
mconcatUS []  = end
mconcatUS [x] = x
mconcatUS xs = do
  xs' <- sequence xs 
  GRef <$> newLoc (Evaluated $! foldl' gunion GEmp xs')

  

{-# RULES
"unionG/unionG1" forall x y z. unionG x y >>= (\w -> unionG w z) = unionGUS x y >>= (\w -> unionG w z)
"unionG/unionG2" forall x y z. unionG x y >>= unionG z = unionGUS x y >>= unionG z
"consG/unionG1"  forall a x z. consG a x >>= (\w -> unionG w z) = consGUS a x >>= (\w -> unionG w z)
"consG/unionG2"  forall a x z. consG a x >>= unionG z = consGUS a x >>= unionG z
#-}


-- | List-version of `unionG`
{-# INLINABLE[1] unionsG #-}
{-# SPECIALIZE unionsG :: [ G Memo a ] -> Memo (G Memo a) #-}
{-# SPECIALIZE unionsG :: [ G IO a ] -> IO (G IO a) #-}
{-# SPECIALIZE unionsG :: [ G (MemoST s) a ] -> MemoST s (G (MemoST s) a) #-}
unionsG :: Memoizable m => [ G m a ] -> m (G m a)
unionsG []     = return GEmp 
unionsG [x]    = return x
unionsG (x:xs) = unionG x =<< unionsG xs 
-- unionsG [x,y] = unionG x y 
-- unionsG xs  = GRef <$> newLoc (Evaluated $ GUnions xs)

{-# INLINE initValue #-}
initValue :: Memoizable m => m (G m a)
initValue = GRef <$> newLoc (Evaluated GEmp)

{-# INLINE assignValue #-}
assignValue :: Memoizable m => G m a -> m (G m a) -> m ()
assignValue (GRef loc) g = writeLoc loc (Suspended g)


-- | Mutual recursive definition of graphs to construct cyclic graphs
{-# SPECIALIZE
    gfixG :: Int -> ([G Memo a] -> Memo [G Memo a])
             -> Memo [G Memo a] #-}
{-# SPECIALIZE
    gfixG :: Int -> (Vector (G Memo a) -> Memo (Vector (G Memo a)))
             -> Memo (Vector (G Memo a)) #-}
{-# SPECIALIZE
    gfixG :: Int -> ([G IO a] -> IO [G IO a]) -> IO [G IO a] #-}
{-# SPECIALIZE
    gfixG :: Int -> (Vector (G IO a) -> IO (Vector (G IO a)))
             -> IO (Vector (G IO a)) #-}
{-# SPECIALIZE
    gfixG :: Int -> ([G (MemoST s) a] -> MemoST s [G (MemoST s) a])
             -> MemoST s [G (MemoST s) a] #-}
{-# SPECIALIZE
    gfixG :: Int -> (Vector (G (MemoST s) a) -> MemoST s (Vector (G (MemoST s) a)))
             -> MemoST s (Vector (G (MemoST s) a)) #-}
gfixG :: (Shaped t, Memoizable m) =>
         Shape t -> (t (G m a) -> m (t (G m a)))
         -> m (t (G m a))
gfixG !n f = do
  xs <- generateM n (const initValue)
  let m = f xs
  ref <- newLoc $ Suspended m 
  imapM_ (\i r -> assignValue r $ do
             x <- resolveLoc ref
             return $ index x i) xs 
  return xs

-- | A specialized version of `gfixG`
{-# SPECIALIZE fixG :: (G Memo a -> Memo (G Memo a))
                          -> Memo (G Memo a) #-}
{-# SPECIALIZE fixG :: (G IO a -> IO (G IO a)) -> IO (G IO a) #-}
{-# SPECIALIZE fixG :: (G (MemoST s) a -> MemoST s (G (MemoST s) a)) -> MemoST s (G (MemoST s) a) #-}
{-# INLINE[1] fixG #-}
fixG :: Memoizable m => (G m a -> m (G m a)) -> m (G m a)
fixG f = do
  x <- initValue
  assignValue x (f x)
  return x 

{-# RULES 
"fixG-unionG2" forall e. fixG (\x -> unionG x e) = return e
"fixG-unionG1" forall e. fixG (\x -> unionG e x) = return e 
#-}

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
            v <- go loc' $! S.insert (locID loc) proced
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
  gparaG :: Int -> (a -> G Memo a -> (Vector (G Memo a)) -> Memo (Vector (G Memo a))) ->
            G Memo a -> Memo (Vector (G Memo a))
 #-}
{-# SPECIALIZE
  gparaG :: Int -> (a -> G IO a -> [G IO a] -> IO [G IO a]) ->
            G IO a -> IO [G IO a]
 #-}
{-# SPECIALIZE
  gparaG :: Int -> (a -> G IO a -> (Vector (G IO a)) -> IO (Vector (G IO a))) ->
            G IO a -> IO (Vector (G IO a))
 #-}
{-# SPECIALIZE
  gparaG :: Int -> (a -> G (MemoST s) a -> (Vector (G (MemoST s) a)) -> MemoST s (Vector (G (MemoST s) a))) ->
            G (MemoST s) a -> MemoST s (Vector (G (MemoST s) a))
 #-}
{-# INLINABLE[1] gparaG #-}
gparaG :: (Memoizable m, Shaped t) =>
          Shape t -> (a -> G m a -> t (G m a) -> m (t (G m a))) ->
          G m a -> m (t (G m a))
gparaG !n f = \arg -> do
  !memo <- newRef IM.empty
  go memo arg
    where      
      go memo v =
        case v of
          GEmp      ->
            generateM n (const end) 
          GCons a x ->
            go memo x >>= f a x
          GUnion x y -> do 
            x' <- go memo x 
            y' <- go memo y 
            Sh.zipWithM unionG x' y'
          GRef loc -> goLoc memo loc 

      goLoc memo loc = do
        let !key = locID loc 
        tb <- readRef memo
        case IM.lookup key tb of
          Just ws ->
            debug ("Lookup succeeds: " ++ show key ++ " -> " ++ showR ws) $
            return ws
          Nothing -> do 
            ws <- generateM n (const initValue) 
            writeRef memo (IM.insert key ws tb)
            debug ("Inserted entry:  " ++ show key ++ " -> " ++ showR ws) $ return ()
            let resultsM = readLocUpdate loc >>= go memo
            ref <- newLoc (Suspended resultsM)
            imapM_ (\i r ->
                       assignValue r $ do 
                         rs <- resolveLoc ref -- resultsM
                         return $ index rs i) ws 
            -- zipWithM_ assignValue ws $
            --   map (\i -> do { rs <- resultsM; return $ rs !! i }) [0..(n-1)]
            return ws

        where
          showR ws = show (toList $ fmap unGRef ws)        
            where
              unGRef (GRef loc) = loc 
            

-- | A specialized version of `gparaG1 
paraG :: Memoizable m => 
         (a -> G m a -> G m a -> m (G m a))
             -> G m a -> m (G m a)         
-- paraG f arg = head <$> gparaG 1 (\l g r -> (:[]) <$> f l g (head r)) arg 
paraG f arg = coerce <$> gparaG 1 (\l g  r -> I <$> f l g (coerce r)) arg 
{-# INLINABLE paraG #-}


newtype I a = I { runI :: a }

instance Functor I where
  fmap f = coerce . f . coerce

instance Foldable I where
  foldMap f (I a) = f a 

instance Traversable I where
  traverse f (I a) = fmap I (f a)

instance Shaped I where
  type Shape I = Int
  type Index I = Int

  indices _ = [0]
  size _    = 1
  shape _   = 1
  
  generate _ f = I (f 0)
  generateM _ f = fmap I (f 0)
  
  imap f (I x) = I (f 0 x)
  imapM_ f (I x) = f 0 x >> return ()
  
  zipWith f (I a) (I b) = I (f a b)

  index (I a) _ = a
  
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
        GRef loc -> goLoc memo loc

      goLoc memo loc = do {
        ; let key = locID loc
        ; tb <- readRef memo
        ; if IS.member key tb then
            return True
          else do
            writeRef memo $! IS.insert key tb
            readLocUpdate loc >>= go memo }

-- -- | A version of `toGraph` to obtain epsilon-free graphs 
-- {-# SPECIALIZE toGraph' :: Ord a => G Memo a -> Memo (Graph a) #-}
-- {-# SPECIALIZE toGraph' :: Ord a => G IO a -> IO (Graph a) #-}
-- {-# SPECIALIZE toGraph' :: Ord a => G (MemoST s) a -> MemoST s (Graph a) #-}
-- toGraph' :: (Memoizable m, Ord a) => G m a -> m (Graph a)
-- toGraph' = toGraph 


-- | Converts internal repretation `G` to `Graph`. 
{-# SPECIALIZE toGraph :: Ord a => G Memo a -> Memo (Graph a) #-}
{-# SPECIALIZE toGraph :: Ord a => G IO a -> IO (Graph a) #-}
{-# SPECIALIZE toGraph :: Ord a => G (MemoST s) a -> MemoST s (Graph a) #-}
toGraph :: (Memoizable m, Ord a) => G m a -> m (Graph a)
toGraph !v = removeDup <$> do
  memo <- newRef IM.empty
  counter <- newRef 0
  n <- newNode counter 
  (eMap, r, b) <- go n v counter memo (IM.fromList [(0,[]), (n,[])])
  return $ Graph r (if b then IM.insertWith (++) n [] eMap else eMap)
    where     
      newNode counter = do
        i <- readRef counter
        let j = i+1
        writeRef counter $! j
        return j

      go n v counter memo eMap = 
        case v of
          GEmp ->
            return (eMap, 0, False)
          GCons a x -> do
            n' <- newNode counter
            (eMap', r, _) <- go n' x counter memo eMap
            let !eMap'' = IM.insertWith (++) n [LabTo a r] eMap'
            return (eMap'', n, True)
          GUnion x y -> do
            (eMap1, r1, b1) <- go n x counter memo eMap
            (eMap2, r2, b2) <- go n y counter memo eMap1
            let !b = b1 || b2 
            return (eMap2, n, b)
            -- n1 <- newNode counter 
            -- n2 <- newNode counter 
            -- (eMap1,r1,_) <- go n1 x counter memo eMap 
            -- (eMap2,r2,_) <- go n2 y counter memo eMap1
            -- return (IM.insertWith (++) n [EpsTo r1, EpsTo r2] eMap2, n, True)
          GRef loc -> goLoc n loc counter memo eMap

      goLoc n loc counter memo eMap = do
        let key = locID loc 
        tb <- readRef memo
        case IM.lookup key tb of
          Just n  -> return (eMap, n, True)
          Nothing -> do 
            writeRef memo $! IM.insert key n tb
            v <- readLocUpdate loc 
            (eMap, r, b) <- go n v counter memo eMap
            let eMap' = IM.insertWith (++) n [] eMap 
            if b then return (eMap, r, b) else return (eMap', r, True)
            

data TermRepl a = TEmp
                | TCons a (TermRepl a)
                | TUnion  (TermRepl a) (TermRepl a)
                | TLoc    LocInt 

type HeapRepl a = [(LocInt, TermRepl a)]                  
                  
newtype LocInt = LocInt Int 

instance Show LocInt where
  show (LocInt 0) = "NULL"
  show (LocInt x) = "@" ++ show x 

data Repl a = Repl (TermRepl a) (HeapRepl a)

instance Show a => Show (Repl a) where
  show (Repl i hs) =
    "Root:\n"++
    "  " ++ show i ++ "\n" ++ 
    "Heap:\n"++
    concat [ "  " ++ show i ++ ": \t" ++ show t ++ "\n" |  (i,t) <- hs ]

instance Show a => Show (TermRepl a) where
  show = go False
    where
      parensIf b s = if b then "(" ++ s ++ ")" else s 
      
      go b TEmp = "*"
      go b (TCons a x)  = parensIf b $
                          show a ++ " : " ++ go False x
      go b (TUnion x y) = parensIf b $
                          go True x ++ " U " ++ go True y
      go b (TLoc loc)   = show loc 
                          

asTerm ::  Memoizable m => G m a -> m (Repl a) 
asTerm v = do
  memo    <- newRef IS.empty 
  (es,r)  <- go v memo []
  return $ Repl r es 
    where
      goLoc loc memo aes = do {
        ; let key = locID loc
        ; tb <- readRef memo
        ; if IS.member key tb then 
            return (aes, TLoc (LocInt key))
          else do 
            writeRef memo $! IS.insert key tb
            v <- readLocUpdate loc
            (es, r) <- go v memo aes
            return ((LocInt key, r):es, TLoc (LocInt key))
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
                loc <- newLoc $! Evaluated GEmp
                writeRef memo $! IM.insert n (GRef loc) tb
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

