{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE TypeApplications #-}

module MyData.Tree
  ( Tree,
    buildTree,
    buildTree_,
    eulerTour,
    treeDepth,
    treeDP,
    extractTreeData,
    getLeaves,
    lcaCalculator,
    treeDistCalculator,
  )
where

import Control.Monad (forM_)
import Data.Array.IArray (IArray, Ix, accumArray, (!))
import Data.Array.MArray (MArray (newArray), writeArray)
import Data.Array.ST (runSTUArray)
import Data.Array.Unboxed (UArray)
import Data.List (foldl')
import Data.Semigroup (Min (Min, getMin))
import MyData.SparseTable (calcBySparseTable)
import MyGraph (buildG)

data Tree i a = Node {getNodeIdx :: !i, datTree :: !a, childrenTree :: ![Tree i a]}
  deriving (Show)

buildTree :: (Ix i, IArray a e) => (i, i) -> i -> [(i, i)] -> a i e -> Tree i e
buildTree idxBound root edges dat = buildTree' root root
  where
    graph = buildG idxBound edges
    buildTree' root' parent = Node root' (dat ! root') (map (`buildTree'` root') (filter (/= parent) (graph ! root')))

buildTree_ :: (Ix i) => (i, i) -> i -> [(i, i)] -> Tree i ()
buildTree_ idxBound root edges = buildTree' root root
  where
    graph = buildG idxBound edges
    buildTree' root' parent = Node root' () (map (`buildTree'` root') (filter (/= parent) (graph ! root')))

eulerTour :: Tree i a -> [i] -> [i]
eulerTour (Node i _ children) acc = i : foldl' (\acc' child -> eulerTour child (i : acc')) acc children

treeDepth :: (Ix i) => Tree i a -> (i, i) -> UArray i Int
treeDepth tree idxBound = runSTUArray $ do
  dist <- newArray idxBound maxBound
  let loop tree' cd = do
        writeArray dist (getNodeIdx tree') cd
        forM_ (childrenTree tree') $ \nTree -> loop nTree (cd + 1)
  loop tree 0
  return dist

treeDP :: (i -> e -> [e'] -> e') -> Tree i e -> Tree i e'
treeDP f (Node i dat children) = Node i datCalc childrenCalc
  where
    !childrenCalc = map (treeDP f) children
    !datCalc = f i dat (map datTree childrenCalc)

flattenTree :: Tree i e -> [(i, e)] -> [(i, e)]
flattenTree (Node i dat children) acc = (i, dat) : foldl' (flip flattenTree) acc children

extractTreeData :: (IArray a e, Ix i) => Tree i e -> (i, i) -> a i e
extractTreeData tree idxBound = accumArray (\_ x -> x) undefined idxBound (flattenTree tree [])

getLeaves :: Tree i e -> [i] -> [i]
getLeaves (Node i _ []) acc = i : acc
getLeaves (Node _ _ children) acc = foldl' (flip getLeaves) acc children

lcaCalculator :: (Ix i, Bounded i) => Tree i e -> (i, i) -> (i, i) -> i
lcaCalculator tree idxBound = snd . getMin . solve
  where
    euler = eulerTour tree []
    depths = treeDepth tree idxBound
    eulerDepth = map (\i' -> Min (depths ! i', i')) euler
    nodeidx2euleridx = accumArray @UArray (\_ x -> x) (-1) idxBound (zip euler [0 :: Int ..])
    solveEulerIdx = calcBySparseTable eulerDepth
    solve (l, r) = solveEulerIdx (min lEulerIdx rEulerIdx, max lEulerIdx rEulerIdx + 1)
      where
        lEulerIdx = nodeidx2euleridx ! l
        rEulerIdx = nodeidx2euleridx ! r

treeDistCalculator :: (Ix i, Bounded i) => Tree i e -> (i, i) -> (i, i) -> Int
treeDistCalculator tree idxBound = solve
  where
    lca = lcaCalculator tree idxBound
    depths = treeDepth tree idxBound
    solve (i1, i2) = depths ! i1 + depths ! i2 - 2 * depths ! lca (i1, i2)
