module MyData.SparseTable
  ( calcBySparseTable,
  )
where

import Control.Monad (forM_)
import Data.Array.IArray ((!))
import Data.Array.MArray
  ( MArray (newArray),
    readArray,
    writeArray,
  )
import Data.Array.ST (runSTArray)
import Data.Bits (Bits (bit))
import MyBits (msbIdx)
import MyUtil (unreachable)

-- 0-idxed，開区間での<>の結果を返す
-- モノイドは冪等(for all x, x <> x = x)でなければならない
calcBySparseTable :: (Monoid a) => [a] -> (Int, Int) -> a
calcBySparseTable [] = unreachable
calcBySparseTable xs = solve
  where
    n = length xs
    k = msbIdx n
    table = runSTArray $ do
      ret <- newArray ((0, 0), (k, n)) undefined
      forM_ (zip [0 ..] xs) $ \(i, x) -> writeArray ret (0, i) x
      forM_ [1 .. k] $ \i -> forM_ [0 .. n - bit i] $ \j -> do
        prev1 <- readArray ret (i - 1, j)
        prev2 <- readArray ret (i - 1, j + bit (i - 1))
        writeArray ret (i, j) (prev1 <> prev2)
      return ret
    solve (l, r)
      | l >= r = unreachable
      | otherwise = table ! (k', l) <> table ! (k', r - bit k')
      where
        m = r - l
        k' = msbIdx m
