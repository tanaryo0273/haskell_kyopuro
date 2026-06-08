module MyMath.Prime
  ( buildPrimeList,
    buildMinPrime,
  )
where

import Control.Monad (forM_, when)
import Data.Array.MArray
  ( MArray (newArray),
    newListArray,
    readArray,
    writeArray,
  )
import Data.Array.ST (runSTUArray)
import Data.Array.Unboxed (UArray)

-- primeList x:
-- 各インデックスが素数かどうか，Boolのリストを返す
buildPrimeList :: Int -> UArray Int Bool
buildPrimeList x = runSTUArray $ do
  ret <- newArray (1, x) True
  writeArray ret 1 False
  forM_ [2 .. x] $ \i -> do
    b <- readArray ret i
    when b $ do
      forM_ [2 * i, 3 * i .. x] $ \j ->
        writeArray ret j False
  return ret

-- minPrime x:
-- 1以上x以下の整数について，それを割り切る最も小さい素数を返す
buildMinPrime :: Int -> UArray Int Int
buildMinPrime x = runSTUArray $ do
  ret <- newListArray (1, x) [1 .. x]
  forM_ [2 .. x] $ \i -> do
    i' <- readArray ret i
    when (i == i') $ do
      forM_ [2 * i, 3 * i .. x] $ \j ->
        writeArray ret j i
  return ret
