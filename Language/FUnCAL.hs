{-# LANGUAGE BangPatterns, NoMonomorphismRestriction #-}

module Language.FUnCAL 
    ( module Language.FUnCAL.Base
    , module Language.FUnCAL.Graph
    , end, (>:)
    , gforG, forG, gfoldG, foldG
    , ifM, nthM
    )  where 


import Language.FUnCAL.Base 
import Language.FUnCAL.Graph 


{-# INLINE end #-}
end :: Memoizable m => m (G m a) 
end = empG 

infixr 5 >: 
{-# INLINE (>:) #-}
(>:) :: Memoizable m => a -> m (G m a) -> m (G m a)
(>:) = consG 

-- {-# INLINE paraG #-}
-- paraG :: Memoizable m => (a -> G a -> G a -> m (G a)) -> G a -> m (G a) 
-- paraG f g = fmap head $ gparaG 1 (\a x [r] -> sequence [f a x r]) g

gforG :: Memoizable m => Int -> (a -> m (G m a) -> m [m (G m a)])
                         -> m (G m a) -> m [m (G m a)]
gforG !n f = gparaG n (\a x _ -> f a x)


forG :: Memoizable m => (a -> m (G m a) -> m (G m a))
                         -> m (G m a) -> m (G m a)
forG f g = head =<< gparaG 1 (\a x _ -> return [f a x]) g

gfoldG :: Memoizable m => Int -> (a -> m [m (G m a)] -> m [m (G m a)])
                          -> m (G m a) -> m [m (G m a)]
gfoldG !n f = gparaG n (\a _ r -> f a r)

foldG :: Memoizable m => (a -> m (G m a) -> m (G m a))
                         -> m (G m a) -> m (G m a) 
foldG f g = head =<< gparaG 1 (\a _ r -> return [f a (r >>= head)]) g

{-# SPECIALIZE ifM :: Memo Bool -> Memo a -> Memo a -> Memo a #-}
ifM :: Monad m => m Bool -> m a -> m a -> m a 
ifM b t f = b >>= (\x -> if x then t else f) 

{-# SPECIALIZE nthM :: Int -> Memo [Memo a] -> Memo a #-}
nthM :: Monad m => Int -> m [m a] -> m a 
nthM n x = x >>= (!! n)

{-
test1 = fixG (\a -> 1 >: return a)
test2 = fmap head $ gfixG 2 (\[a,b] -> sequence [ "A" >: return b, "B" >: return a ])
test3 = foldG (\a r -> return r) =<< fixG (\a -> 1 >: return a)

test4 = fixG (\a -> (1 >: return a) `unionG` (2 >: end))

test5 = forG (\a x ->
               forG (\b y -> 
                      if a == b then return y else end) x) 
           =<< (fixG (\a -> 1 >: 1 >: 3 >: return a))
-}
