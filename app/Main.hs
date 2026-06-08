{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeApplications #-}

import Debug.Trace (traceShow)
import MyIO (int, ints3)
import MyImports

main = do
  n <- int
  txas <- replicateM n ints3
  let step (acc, prevt) (t, x, a) = (map calc [0 .. 4], t)
        where
          calc i
            | prevmax == minBound = minBound
            | i == x = prevmax + a
            | otherwise = prevmax
            where
              prevx = [max 0 (i - t + prevt) .. min 4 (i + t - prevt)]
              prevmax = maximum (map (acc !!) prevx)
      ans = foldl' step ([0, minBound, minBound, minBound, minBound], 0) txas
  print $ maximum $ fst ans
