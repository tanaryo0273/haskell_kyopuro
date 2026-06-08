{-# LANGUAGE FlexibleContexts #-}

module MyAlgorithm.BinSearch
  ( binSearch,
    revBinSearch,
    binSearchFloat,
    binSearchST,
    lowerBound,
    lowerBoundST,
    upperBound,
    upperBoundST,
  )
where

import Control.Monad.ST (ST)
import Data.Array.IArray (IArray (..), (!))
import Data.Array.MArray (MArray (getBounds), readArray)

-- biSearch f min_ans max_ans :
-- f xはx小さい順に..., F, F, T, T, ...となる
-- f xがmin_ans <= x <= max_ansで初めてTrueとなるxを返す
-- f max_ans = True, min_ans < max_ansが必要
binSearch :: (Integral a) => (a -> Bool) -> a -> a -> a
binSearch f min_ans max_ans
  | max_ans == min_ans + 1 = if f min_ans then min_ans else max_ans
  | f mid = binSearch f min_ans mid
  | otherwise = binSearch f mid max_ans
  where
    mid = (min_ans + max_ans) `div` 2

-- revBiSearch f min_ans max_ans :
-- f xはx小さい順に..., T, T, F, F, ...となる
-- f xがmin_ans <= x <= max_ansで最後にTrueとなるxを返す
-- f min_ans = True, min_ans < max_ansが必要
revBinSearch :: (Integral a, Show a) => (a -> Bool) -> a -> a -> a
revBinSearch f min_ans max_ans
  | max_ans == min_ans + 1 = if f max_ans then max_ans else min_ans
  | f mid = revBinSearch f mid max_ans
  | otherwise = revBinSearch f min_ans mid
  where
    mid = (min_ans + max_ans) `div` 2

binSearchFloat :: (Fractional a, Ord a) => (a -> Bool) -> a -> a -> a -> a
binSearchFloat f min_ans max_ans precision
  | max_ans - min_ans < precision = if f min_ans then min_ans else max_ans
  | f mid = binSearchFloat f min_ans mid precision
  | otherwise = binSearchFloat f mid max_ans precision
  where
    mid = (min_ans + max_ans) / 2

binSearchST :: (Integral a) => (a -> ST s Bool) -> a -> a -> ST s a
binSearchST f min_ans max_ans | max_ans == min_ans + 1 = do
  b <- f min_ans
  if b then return min_ans else return max_ans
binSearchST f min_ans max_ans = do
  let mid = (min_ans + max_ans) `div` 2
  b <- f mid
  if b then binSearchST f min_ans mid else binSearchST f mid max_ans

-- lowerBound l x :
-- ソート済みlでl ! i >= xとなる最小のiを返す
-- 存在しない場合はend + 1を返す
lowerBound :: (IArray a e, Ord e) => a Int e -> e -> Int
lowerBound l x
  | start > end = start
  | l ! end < x = end + 1
  | start == end = start
  | otherwise = binSearch (\i -> l ! i >= x) start end
  where
    (start, end) = bounds l

lowerBoundST :: (MArray a e (ST s), Ord e) => a Int e -> e -> ST s Int
lowerBoundST xs y = do
  (si, ei) <- getBounds xs
  max_v <- readArray xs ei
  if max_v < y
    then
      return $ ei + 1
    else
      if si == ei
        then
          return si
        else
          binSearchST
            ( \i -> do
                val <- readArray xs i
                return $ val >= y
            )
            si
            ei

-- upperBound l x :
-- ソート済みlでl ! i > xとなる最小のiを返す
-- 存在しない場合はend + 1を返す
upperBound :: (IArray a e, Ord e) => a Int e -> e -> Int
upperBound l x
  | start > end = start
  | l ! end <= x = end + 1
  | start == end = start
  | otherwise = binSearch (\i -> l ! i > x) start end
  where
    (start, end) = bounds l

upperBoundST :: (MArray a e (ST s), Ord e) => a Int e -> e -> ST s Int
upperBoundST xs y = do
  (si, ei) <- getBounds xs
  max_v <- readArray xs ei
  if max_v <= y
    then
      return $ ei + 1
    else
      if si == ei
        then
          return si
        else
          binSearchST
            ( \i -> do
                val <- readArray xs i
                return $ val > y
            )
            si
            ei
