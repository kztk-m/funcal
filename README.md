FUnCAL
======

What is this?
-------------

This package provides a set of functions for
graph transformations that respect bisimilarity of graphs.
Sharings and cycles are transparent in such bisimilarity-respecting graphs.

How to Use?
-----------

Just import "Language.FUnCAL".

    Prelude> :l Language.FUnCAL
    ...
    *Language.FUnCAL>

### Construction of Graph Data

A singleton graph is made by `end`.

    *Language.FUnCAL> :t end
    end :: Memoizing m => m (G m a)
    *Language.FUnCAL> run $ end
    R: 0
    E: 0, 1

Here, `m (G m a)` is a type for FUnCAL expressions, `run :: Ord a =>
(forall m. (Memoizing m, MonadFix m) => G m a) -> Graph a` evaluates
FUnCAL expressions to graphs.

The library handles rooted graphs. We can add an edge to the root of a
graph by using `(<:>)`.

    *Language.FUnCAL> :t (<:>)
    (<:>) :: Memoizing m => a -> m (G m a) -> m (G m a)
    *Language.FUnCAL> run $ "A" <:> end
    R: 1
    E: 0, 1 --[ "A" ]-> 0

We can take "union" of the set of edges of the root nodes of graphs by
`<>` (defined in `Data.Monoid`).

    *Language.FUnCAL> import Data.Monoid
    *Language.FUnCAL> :t (<>)
    (<>) :: Monoid m => m -> m -> m
    *Language.FUncAL> run $ ("A" <:> end) <> ("B" <:> end) <> ("C" <:> end)
    R: 1
    E: 0,
       1 --[ "A" ]-> 0,
         --[ "B" ]-> 0,
         --[ "C" ]-> 0

A cyclic graph is used by `fixG` or `gfixG`.

    *Language.FUnCAL> :t fixG
    fixG :: Memoizing m => (G m a -> m (G m a)) -> m (G m a)
    *Language.FUnCAL> :t gfixG
    gfixG
      :: (Shaped t, Memoizing m) =>
           Shape t -> (t (G m a) -> m (t (G m a))) -> m (t (G m a))    gfixG
    *Language.FUnCAL> run $ fixG (\x -> "A" <:> "B" <:> return x)
    R: 1
    E: 0, 1 --[ "A" ]-> 2, 2 --[ "B" ]-> 1

The function `gfixG` allow mutual recursive definitions as follows.

    *Language.FUnCAL> run $ head <$> gfixG 2 (\[x,y] -> sequence ["A" <:> return y, "B" <:> return x])
    R: 1
    E: 0, 1 --[ "A" ]-> 2, 2 --[ "B" ]-> 1

The function `gfixG` can also be used to introduce sharings (but,
there is no way to know whether a node is shared or not in our
system.)

    *Language.FUnCAL> run $ head <$> gfixG 2 (\[x,y] -> sequence [mconcat ["A" <:> return y, "B" <:> return y], "C" <:> end])
    R: 1
    E: 0,
       1 --[ "A" ]-> 2,
         --[ "B" ]-> 2,
       2 --[ "C" ]-> 0

The library also provides the function `graph`, which is useful with
the "RecursiveDo" extension.

    *Language.FUnCAL> run $ do { rec { a <- graph $ "A" <:> return b; b <- graph $ "B" <:> return a} ; return a }
    R: 1
    E: 0, 1 --[ "A" ]-> 2, 2 --[ "B" ]-> 1

This notation is sometimes convinient, but users have to put `graph`
for every recursive definitions.

### Transformation of Graphs

The transformations are written by using structural recursions `paraG`
and `gparaG`.

    *Language.FUnCAL> :t paraG
    paraG
      :: Memoizing m =>
         (a -> G m a -> G m a -> m (G m a)) -> G m a -> m (G m a)
    *Language.FUnCAL> :t gparaG
    gparaG
      :: (Shaped t, Memoizing m) =>
         Shape t
         -> (a -> G m a -> t (G m a) -> m (t (G m a)))
         -> G m a
         -> m (t (G m a))

Here is an example of a transformation that "doubles" the edges.

    *Language.FUnCAL> :t paraG (\l _ r -> l <:> l <:> return r)
    paraG (\l _ r -> l <:> l <:> return r)
      :: Memoizing m => G m a -> m (G m a)
    *Language.FUnCAL> run $ fixG (\x -> "A" <:> return x)
    R: 1
    E: 0, 1 --[ "A" ]-> 1
    *Language.FUnCAL> run $ paraG (\l _ r -> l <:> l <:> return r) =<< fixG (\x -> "A" <:> return x)
    R: 1
    E: 0, 1 --[ "A" ]-> 2, 2 --[ "A" ]-> 1

The function `gparaG` is a tupled version `paraG`.

The library also provides `srec` to utilize "RecursiveDo". For non
one-liners, this function would be more useful. Instead of writing

    hasAA t = do
      let f = gfoldG 2 (\a [x,y] -> sequence $
                             if a == "A" then [ return y, "dummy" <:> end ]
                             else             [ return x,  end ] )
      not <$> (f t >>= isEmptyG)

we can write as follows.

    hasAA t = do
        rec f <- srec $ \a x ->
                   if a == "A" then g x
                   else             f x
            g <- srec $ \a x ->
                   if a == "A" then "dummy" <:> end
                   else             end
        not <$> (f t >>= isEmptyG)

But, with this `srec` interface, be careful that the argument of
recursive calls must be `x` of `srec $ \a x -> ...`.

How to Install
--------------

Using `stack` or `cabal` would be the easiest way. Please follow the
standard installation process of these tools.


Known Issues
-------------

  * Type system to guarantee the termination is not implemented.
     * At least in naive implementation,
       runtime check is costy, and static check is incovenient.
  * Some operations are less polymorphic than they can be.

Files
-----

  * README.md --- this file
  * FUnCAL.cabal
  * stack.yaml
  * LICENSE
  * Setup.hs
  * Language
    * FUnCAL.hs --- the main module of the library
    * FUnCAL
       * Internal.hs
       * Internal
           * Memo.hs --- monads used to implement memoized lazy evaluation.
       * Graph.hs --- operations for graphs represented by sets of vertices and edges
       * Shaped.hs --- a type class for shaped datatypes.
  * Examples     --- a few examples
  * UnCAL2FUnCAL --- source files of a converter from UnCAL to FUnCAL
  * Experiments  --- files for experimental results.

Contact Information
-------------------

Kazutaka Matsuda (kztk "at" is "dot" ecei "dot" tohoku "dot" ac "dot" jp)
