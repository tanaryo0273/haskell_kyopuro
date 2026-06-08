module MyMath.ModInt
  ( ModInt,
    powMod',
    powMod,
    invMod,
    int2modint,
    factMod,
    combMod,
    combMod',
  )
where

import Data.Array.IArray (Array, (!))
import Data.List (foldl', scanl')
import MyArray (listArray0idx)

newtype ModInt = ModInt Int deriving (Eq)

modu = 998244353

instance Num ModInt where
  (ModInt a) + (ModInt b) = ModInt ((a + b) `mod` modu)
  (ModInt a) - (ModInt b) = ModInt ((a - b) `mod` modu)
  (ModInt a) * (ModInt b) = ModInt ((a * b) `mod` modu)
  negate (ModInt a) = ModInt ((-a) `mod` modu)
  abs = id
  signum _ = 1
  fromInteger x = ModInt (fromInteger (x `mod` toInteger modu))

instance Show ModInt where
  show (ModInt x) = show x

powMod' :: Int -> Int -> Int -> Int
powMod' _ 0 _ = 1
powMod' a b m
  | even b = powMod' ((am * am) `mod` m) (b `div` 2) m
  | otherwise = (am * powMod' am (b - 1) m) `mod` m
  where
    am = a `mod` m

powMod :: ModInt -> Int -> ModInt
powMod _ 0 = 1
powMod x n
  | even n = powMod (x * x) (n `div` 2)
  | otherwise = x * powMod x (n - 1)

-- 逆元
invMod :: ModInt -> ModInt
invMod a = powMod a (modu - 2)

int2modint :: Int -> ModInt
int2modint = fromInteger . toInteger

-- factMod x
-- x以下について(facts, invFacts)を返す
factMod :: Int -> (Array Int ModInt, Array Int ModInt)
factMod x = (listArray0idx facts, listArray0idx (map invMod facts))
  where
    facts = scanl' (\acc i -> acc * ModInt i) 1 [1 .. x]

-- combMod a b facts invFacts
-- aCb mod moduを計算する
combMod :: Int -> Int -> Array Int ModInt -> Array Int ModInt -> ModInt
combMod a b facts invFacts = facts ! a * invFacts ! b * invFacts ! (a - b)

-- combMod' a b
-- aC b mod moduを計算．bが小さい時用．
combMod' :: Int -> Int -> ModInt
combMod' a b = foldl' (*) 1 (map int2modint [a - b + 1 .. a]) * invMod (foldl' (*) 1 (map int2modint [1 .. b]))
