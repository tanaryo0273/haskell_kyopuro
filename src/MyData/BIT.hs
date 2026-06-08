{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}

module MyData.BIT
  ( BIT,
    newBIT,
    fromListBIT,
    updateBIT,
    queryBIT,
  )
where

import Control.Monad (foldM, forM_)
import Control.Monad.ST (ST)
import Data.Array.ST
  ( MArray (getBounds, newArray),
    STArray,
    modifyArray',
    newListArray,
    readArray,
  )
import Data.Bits (Bits (bit))
import Data.List (scanl')
import MyBits (lsbIdx)

data BIT s a = BIT !Int !(STArray s Int a)

newBIT :: (Num a) => Int -> ST s (BIT s a)
newBIT n = BIT n <$> newArray (1, n) 0

fromListBIT :: (Num a) => [a] -> ST s (BIT s a)
fromListBIT xs = do
  bit <- newBIT (length xs)
  forM_ (zip [1 ..] xs) $ \(i, x) -> updateBIT i x bit
  return bit

-- 1-indexedでインデックスiに+x
updateBIT :: (Num a) => Int -> a -> BIT s a -> ST s ()
updateBIT i x (BIT n array) = go i
  where
    go !i'
      | i' > n = return ()
      | otherwise = do
          modifyArray' array i' (+ x)
          go (i' + bit (lsbIdx i'))

queryBIT :: (Num a) => Int -> BIT s a -> ST s a
queryBIT i (BIT n array) = go i 0
  where
    go !i' !acc
      | i' <= 0 = return acc
      | otherwise = readArray array i' >>= \v -> go (i' - bit (lsbIdx i')) (acc + v)
