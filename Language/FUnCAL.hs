{-# LANGUAGE BangPatterns, NoMonomorphismRestriction #-}

module Language.FUnCAL 
    ( module Language.FUnCAL.Internal
    , module Language.FUnCAL.Graph
    , gforG, forG, gfoldG, foldG
    )  where 


import Language.FUnCAL.Internal
import Language.FUnCAL.Graph 
import Language.FUnCAL.Shaped

-- | Pattern-match like operation
gforG :: (Memoizable m, Shaped t) =>
         Shape t -> (a -> G m a -> m (t (G m a)))
         -> G m a -> m (t (G m a))
gforG !n f = gparaG n (\a x _ -> f a x)
{-# INLINABLE gforG #-}

-- | A specialized version of `gforG` 
forG :: Memoizable m => (a -> G m a -> m (G m a))
                         -> G m a -> m (G m a)
forG f g = paraG (\a x _ -> f a x) g
{-# INLINABLE forG #-}

-- | Fold-like traversal 
gfoldG :: (Memoizable m, Shaped t) =>
          Shape t ->
          (a -> t (G m a) -> m (t (G m a)))
          -> G m a -> m (t (G m a))
gfoldG !n f = gparaG n (\a _ r -> f a r)
{-# SPECIALIZE 
   gfoldG :: Int -> (a -> [G Memo a] -> Memo [G Memo a])
             -> G Memo a -> Memo [G Memo a] #-}
{-# SPECIALIZE
   gfoldG :: Int -> (a -> [G IO a] -> IO [G IO a])
             -> G IO a -> IO [G IO a] #-}
{-# SPECIALIZE
   gfoldG :: Int -> (a -> [G (MemoST s) a] -> MemoST s [G (MemoST s) a])
             -> G (MemoST s) a -> MemoST s [G (MemoST s) a] #-}
{-# INLINABLE gfoldG #-}

-- | A specialized version of `gfoldG`
foldG :: Memoizable m => (a -> G m a -> m (G m a))
                         -> G m a -> m (G m a)
foldG f g = paraG (\a _ r -> f a r) g
{-# SPECIALIZE
   foldG :: (a -> G Memo a -> Memo (G Memo a)) -> G Memo a -> Memo (G Memo a)
  #-}
{-# SPECIALIZE
   foldG :: (a -> G IO a -> IO (G IO a)) -> G IO a -> IO (G IO a)
  #-}
{-# SPECIALIZE
   foldG :: (a -> G (MemoST s) a -> MemoST s (G (MemoST s) a)) -> G (MemoST s) a -> MemoST s (G (MemoST s) a)
  #-}
{-# INLINABLE foldG #-}

