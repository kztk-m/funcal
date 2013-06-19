{-# LANGUAGE BangPatterns, NoMonomorphismRestriction #-}

module Language.FUnCAL 
    ( module Language.FUnCAL.Base
    , module Language.FUnCAL.Graph
    , end, (>:), fixG, gforG, forG, gfoldG, foldG, 
     
    )  where 


import Language.FUnCAL.Base 
import Language.FUnCAL.Graph 
import Control.Monad 



{-# INLINE end #-}
end :: Memoizable m => m (G a) 
end = empG 

infixr 5 >: 
{-# INLINE (>:) #-}
(>:) :: Memoizable m => a -> m (G a) -> m (G a)
(>:) = consG 

{-# INLINE paraG #-}
paraG :: Memoizable m => (a -> G a -> G a -> m (G a)) -> G a -> m (G a) 
paraG f x = fmap head $ gparaG 1 (\a x [r] -> sequence [f a x r]) x 

{-# INLINE fixG #-}
fixG :: Memoizable m => (G a -> m (G a)) -> m (G a)
fixG f = fmap head $ gfixG 1 (\[x] -> sequence [f x]) 

{-# INLINE gforG #-}
gforG :: Memoizable m => Int -> (a -> G a -> m [G a]) -> G a -> m [G a]
gforG !n f = gparaG n (\a x _ -> f a x)

{-# INLINE forG #-}
forG :: Memoizable m => (a -> G a -> m (G a)) -> G a -> m (G a) 
forG f x = fmap head $ gparaG 1 (\a x _ -> sequence [f a x]) x 

{-# INLINE gfoldG #-}
gfoldG :: Memoizable m => Int -> (a -> [G a] -> m [G a]) -> G a -> m [G a]
gfoldG !n f = gparaG n (\a _ r -> f a r)

{-# INLINE foldG #-}
foldG :: Memoizable m => (a -> G a -> m (G a)) -> G a -> m (G a) 
foldG f x = fmap head $ gparaG 1 (\a _ [r] -> sequence [f a r]) x 


---
test1 = fixG (\a -> 1 >: return a)
test2 = fmap head $ gfixG 2 (\[a,b] -> sequence [ "A" >: return b, "B" >: return a ])
test3 = foldG (\a r -> return r) =<< fixG (\a -> 1 >: return a)

test4 = fixG (\a -> (1 >: return a) `unionG` (2 >: end))

test5 = forG (\a x ->
               forG (\b y -> 
                      if a == b then return y else end) x) 
           =<< (fixG (\a -> 1 >: 1 >: 3 >: return a))

