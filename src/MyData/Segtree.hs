{-# LANGUAGE BangPatterns #-}

module MyData.Segtree
  ( Segtree,
    buildSegtree,
    fromListSegtree,
    updateSegtree,
    updateWithSegtree,
    querySegtree,
  )
where

import Data.List (foldl')
import MyUtil (unreachable)

data Segtree a
  = SegLeaf {indexSeg :: {-# UNPACK #-} !Int, valSeg :: !a}
  | SegNode {lTreeSeg :: !(Segtree a), rTreeSeg :: !(Segtree a), lBoundSeg :: {-# UNPACK #-} !Int, rBoundSeg :: {-# UNPACK #-} !Int, valSeg :: !a}
  deriving (Show)

buildSegtree :: (Monoid a) => Int -> Int -> Segtree a
buildSegtree l r
  | l + 1 == r = SegLeaf l mempty
  | otherwise = SegNode left right l r (valSeg left <> valSeg right)
  where
    m = (l + r) `div` 2
    left = buildSegtree l m
    right = buildSegtree m r

-- 1-idxedでセグ木を構築
fromListSegtree :: (Monoid a) => [a] -> Segtree a
fromListSegtree as = foldl' (\cur (i, a) -> updateSegtree i a cur) (buildSegtree 1 (length as + 1)) (zip [1 ..] as)

updateSegtree :: (Monoid a) => Int -> a -> Segtree a -> Segtree a
updateSegtree i x (SegLeaf j _)
  | i == j = SegLeaf j x
  | otherwise = unreachable
updateSegtree i x (SegNode lt rt lb rb _)
  | i < m = let !lt' = updateSegtree i x lt in SegNode lt' rt lb rb (valSeg lt' <> valSeg rt)
  | otherwise = let !rt' = updateSegtree i x rt in SegNode lt rt' lb rb (valSeg lt <> valSeg rt')
  where
    m = (lb + rb) `div` 2

updateWithSegtree :: (Monoid a) => Int -> (a -> a) -> Segtree a -> Segtree a
updateWithSegtree i f st = updateSegtree i (f prev) st
  where
    prev = querySegtree i (i + 1) st

querySegtree :: (Monoid a) => Int -> Int -> Segtree a -> a
querySegtree ql qr (SegLeaf i v)
  | ql <= i && i < qr = v
  | otherwise = mempty
querySegtree ql qr (SegNode lt rt lb rb v)
  | qr <= lb || rb <= ql = mempty
  | ql <= lb && rb <= qr = v
  | otherwise = let !lval = querySegtree ql qr lt; !rval = querySegtree ql qr rt in lval <> rval
