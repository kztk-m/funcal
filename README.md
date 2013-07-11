FUnCAL
======

What is this?
-------------

This package provides a set of functions for 
graph transformations that respect bisimilarity of graphs; 
sharings and cycles are transparent in this system. 

How to Use?
-----------

First of all, load "Language.FUnCAL". 

    Prelude> :l Language.FUnCAL
    ... 
    *Language.FUnCAL> 

### Construction of Graph Data 

A singleton graph is made by `end`.

    *Language.FUnCAL> :t end 
    end :: Memoizable m => LazyG m a
    *Language.FUnCAL> runMemo end 
    R: 0
    V: 0
    E:

Here, `runMemo :: Memo a -> a` executes a memoized computation and
`LazyG m a` is synonym of `m (G m a)` where `G` is a type for the
international representation of graphs.  (Note that `Memo` is an
instance of `Memoizable`.)

The library handles rooted graphs. We can add an edge to the root 
of a graph by using `(>:)`. 

    *Language.FUnCAL> :t (>:)
    (>:) :: Memoizable m => a -> LazyG m a -> LazyG m a
    *Language.FUnCAL> runMemo $ "A" >: end 
    R: 1
    V: 0, 1
    E: 1 --[ "A" ]-> 0

We can take "union" of the set of edges of the root nodes of graphs by
`unionsG`.

    *Language.FUnCAL> :t unionsG
    unionsG :: Memoizable m => [LazyG m a] -> LazyG m a
    *Language.FUnCAL> runMemo $ unionsG [ "A" >: end, "B" >: end, "C" >: end ]
    R: 1
    V: 0, 1, 2, 3, 4
    E: 1 ---> 4,
       1 ---> 3,
       1 ---> 2,
       4 --[ "C" ]-> 0,
       3 --[ "B" ]-> 0,
       2 --[ "A" ]-> 0
    
For efficient graph transformation, &epsilon;-edges are used to
postpone the union operations.

A cyclic graph is used by `fixG` or `gfixG`. 

    *Language.FUnCAL> :t fixG
    fixG :: Memoizable m => (LazyG m a -> LazyG m a) -> LazyG m a
    *Language.FUnCAL> :t gfixG 
    gfixG
      :: Memoizable m =>
         Int -> (m [LazyG m a] -> m [LazyG m a]) -> m [LazyG m a]

    *Language.FUnCAL> runMemo $ fixG (\x -> "A" >: "B" >: x)
    R: 1
    V: 1, 2
    E: 1 --[ "A" ]-> 2, 2 --[ "B" ]-> 1
    
The function `gfixG` allow mutual recursive definitions as follows. 

    *Language.FUnCAL> runMemo $ nthM 0 $ gfixG 2 (\x -> return ["A" >: nthM 1 x, "B" >: nthM 0 x])
    R: 1
    V: 1, 2
    E: 1 --[ "A" ]-> 2, 2 --[ "B" ]-> 1
    *Language.FUnCAL> :t nthM
    nthM :: Monad m => Int -> m [m a] -> m a

The function `gfixG` can also be used to introduce sharings
(but, there is not way to a node is shared or not in our system.)

    *Language.FUnCAL> runMemo $ nthM 0 $ gfixG 2 (\x -> return [unionsG ["A" >: nthM 1 x, "B" >: nthM 1 x], "C" >: end])
    R: 1
    V: 0, 1, 2, 3, 4
    E: 1 ---> 2,
       1 ---> 3,
       3 --[ "B" ]-> 4,
       2 --[ "A" ]-> 4,
       4 --[ "C" ]-> 0

### Transformation of Graphs 

The transformations are written by using graph paramorphisms `paraG` and `gparaG`.

    *Language.FUnCAL> :t paraG
    paraG
      :: Memoizable m =>
         (a -> LazyG m a -> LazyG m a -> LazyG m a)
         -> LazyG m a -> LazyG m a
    *Language.FUnCAL> :t gparaG 
    gparaG
      :: Memoizable m =>
         Int
         -> (a -> LazyG m a -> m [LazyG m a] -> m [LazyG m a])
         -> LazyG m a
         -> m [LazyG m a]

Here is an example of a transformation that "doubles" the edges. 

    *Language.FUnCAL> :t paraG (\l _ r -> l >: l >: r)
    paraG (\l _ r -> l >: l >: r)
      :: Memoizable m => LazyG m a -> LazyG m a
    *Language.FUnCAL> runMemo $ fixG ("A" >:)
    R: 1
    V: 1
    E: 1 --[ "A" ]-> 1
    *Language.FUnCAL> runMemo $ paraG (\l _ r -> l >: l >: r) (fixG ("A" >:))
    R: 1
    V: 1, 2
    E: 1 --[ "A" ]-> 2, 2 --[ "A" ]-> 1

The function `gparaG` is a tupled version `paraG`. 

How to Install
--------------

### Requirement 

We have tested GHC 7.4.1 and 7.6.3 provided by [Haskell
Platform](http://www.haskell.org/platform/). Maybe newer or a bit
older version works correctly.

The following package is required to use our library.  However, since
they are provided by Haskell Platform, no additional effort is
required if you installed the latest or a few previous versions of
Haskell Platform.

 * deepseq 1.3.* or newer?
 * container 0.5.* or newer ? 
 * mtl 2.1.* or newer?
 * pretty 1.1.* or newer?

### Building Process 

Just for test, it is not necessary to install the library. 
Loading the module "Language.FUnCAL" is enough. 

To install, you can use [cabal](http://www.haskell.org/cabal/) to
install the package.

    $ cabal configure 
    $ cabal build 
    $ cabal install 

Known Issues 
-------------

  * The current implementation of &epsilon;-elimination is 
    a bit too slow. 
  * The current bottleneck of the computation is (=<<); almost 50% of 
    the execution time was taken by (=<<) in several experiments we conducted. 
  * Currently, this is no facilities to load a graph from a file. 
  * Type system to guarantee the termination is not implemented. 
  * Some operations are less polymorphic than they can be. 
 
Files 
-----

  * README.md --- this file 
  * LICENSE 
  * Setup.hs 
  * Language 
    * FUnCAL.hs --- the main module of the library 
    * FUnCAL
       * Base.hs  --- graph operators on the internal representation of graphs 
       * Graph.hs --- operations for graphs represented by sets of vertices and edges
  * UnCAL2FUnCAL --- a source files of a converter from UnCAL to FUnCAL 
  * Experiments --- a source files for experiments 

Contact Information
-------------------

Kazutaka Matsuda (kztk "at" is "dot" s "dot" u-tokyo "dot" ac "dot" jp)
