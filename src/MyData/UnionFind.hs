module MyData.UnionFind
  ( UnionFind,
    newUF,
    unionUF,
    isSameUF,
    getSizeUF,
  )
where

import Control.Monad (when)
import Control.Monad.ST (ST)
import Data.Array.ST
  ( Ix (range),
    MArray (newArray),
    STArray,
    STUArray,
    newListArray,
    readArray,
    writeArray,
  )

data UnionFind s i = UnionFind (STArray s i i) (STUArray s i Int)

newUF :: (Ix i) => (i, i) -> ST s (UnionFind s i)
newUF rangeVal = UnionFind <$> newListArray rangeVal (range rangeVal) <*> newArray rangeVal 1

getRootUF :: (Ix i) => UnionFind s i -> i -> ST s i
getRootUF uf@(UnionFind parent _) x = do
  p <- readArray parent x
  if p == x
    then return x
    else do
      p' <- getRootUF uf p
      writeArray parent x p'
      return p'

unionUF :: (Ix i) => UnionFind s i -> i -> i -> ST s ()
unionUF uf@(UnionFind parent size) x y = do
  rx <- getRootUF uf x
  ry <- getRootUF uf y
  when (rx /= ry) $ do
    sizeX <- readArray size rx
    sizeY <- readArray size ry
    if sizeX > sizeY
      then do
        writeArray parent ry rx
        writeArray size rx (sizeX + sizeY)
      else do
        writeArray parent rx ry
        writeArray size ry (sizeX + sizeY)

isSameUF :: (Ix i) => UnionFind s i -> i -> i -> ST s Bool
isSameUF uf x y = (==) <$> getRootUF uf x <*> getRootUF uf y

getSizeUF :: (Ix i) => UnionFind s i -> i -> ST s Int
getSizeUF uf@(UnionFind _ size) x = do
  r <- getRootUF uf x
  readArray size r
