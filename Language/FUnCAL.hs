{-# LANGUAGE BangPatterns, NoMonomorphismRestriction #-}

module Language.FUnCAL 
    ( module Language.FUnCAL.Base
    , module Language.FUnCAL.Graph
    , gforG, forG, gfoldG, foldG
    , ifM, nthM
    )  where 


import Language.FUnCAL.Base 
import Language.FUnCAL.Graph 


-- | Pattern-match like operation
gforG :: Memoizable m => Int -> (a -> G m a -> m [G m a])
                         -> G m a -> m [G m a]
gforG !n f = gparaG n (\a x _ -> f a x)

-- | A specialized version of `gforG` 
forG :: Memoizable m => (a -> G m a -> m (G m a))
                         -> G m a -> m (G m a)
forG f g = head <$> gparaG 1 (\a x _ -> sequence [f a x]) g

-- | Fold-like traversal 
gfoldG :: Memoizable m => Int -> (a -> [G m a] -> m [G m a])
                          -> G m a -> m [G m a]
gfoldG !n f = gparaG n (\a _ r -> f a r)

-- | A specialized version of `gfoldG`
foldG :: Memoizable m => (a -> G m a -> m (G m a))
                         -> G m a -> m (G m a)
foldG f g = head <$> gparaG 1 (\a _ r -> sequence [f a (head r)]) g

-- | Monadic version of if
{-# SPECIALIZE ifM :: Memo Bool -> Memo a -> Memo a -> Memo a #-}
ifM :: Monad m => m Bool -> m a -> m a -> m a 
ifM b t f = b >>= (\x -> if x then t else f) 

-- | Monadic version of `(!!)`
{-# SPECIALIZE nthM :: Int -> Memo [a] -> Memo a #-}
nthM :: Monad m => Int -> m [a] -> m a 
nthM n x = fmap (!! n) x 

