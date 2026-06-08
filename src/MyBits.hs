module MyBits (msbIdx, lsbIdx) where

import Data.Bits (FiniteBits (countLeadingZeros, countTrailingZeros, finiteBitSize))

msbIdx :: (FiniteBits a) => a -> Int
msbIdx x = finiteBitSize x - countLeadingZeros x - 1

lsbIdx :: (FiniteBits a) => a -> Int
lsbIdx = countTrailingZeros
