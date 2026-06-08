{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module MyData.LazySegtree
  ( SegAction,
    LazySegtree,
    buildLazySegtree,
    updateRange,
    queryLazySegtree,
  )
where

import Data.Semigroup (First (First), Max (Max), Sum (Sum))

class (Monoid a, Monoid f) => SegAction f a where
  applyAction :: f -> Int -> a -> a

-- 区間更新，最大クエリ
instance SegAction (Maybe (First Int)) (Max Int) where
  applyAction Nothing _ v = v
  applyAction (Just (First x)) _ _ = Max x

-- 区間加算，最大クエリ
instance SegAction (Sum Int) (Max Int) where
  applyAction (Sum x) c (Max v) = Max (v + x * c)

instance SegAction (Sum Int) (Sum Int) where
  applyAction (Sum x) c (Sum v) = Sum (v + x * c)

data LazySegtree f a
  = LSegLeaf
      { indexLSeg :: {-# UNPACK #-} !Int,
        valLSeg :: !a
      }
  | LSegNode
      { lTreeLSeg :: !(LazySegtree f a),
        rTreeLSeg :: !(LazySegtree f a),
        lBoundLSeg :: {-# UNPACK #-} !Int,
        rBoundLSeg :: {-# UNPACK #-} !Int,
        valLSeg :: !a,
        lazyTag :: !f
      }

buildLazySegtree :: (Monoid a, Monoid f) => Int -> Int -> LazySegtree f a
buildLazySegtree l r
  | l + 1 == r = LSegLeaf l mempty
  | otherwise = LSegNode left right l r (valLSeg left <> valLSeg right) mempty
  where
    m = (l + r) `div` 2
    left = buildLazySegtree l m
    right = buildLazySegtree m r

applyTag :: (SegAction f a) => f -> LazySegtree f a -> LazySegtree f a
applyTag f (LSegLeaf i v) = LSegLeaf i (applyAction f 1 v)
applyTag f (LSegNode lt rt lb rb v tag) =
  LSegNode lt rt lb rb (applyAction f (rb - lb) v) (f <> tag)

updateRange :: (SegAction f a) => Int -> Int -> f -> LazySegtree f a -> LazySegtree f a
updateRange ql qr f leaf@(LSegLeaf i _)
  | ql <= i && i < qr = applyTag f leaf
  | otherwise = leaf
updateRange ql qr f node@(LSegNode lt rt lb rb _ tag)
  | qr <= lb || rb <= ql = node
  | ql <= lb && rb <= qr = applyTag f node
  | otherwise = LSegNode newLt newRt lb rb (valLSeg newLt <> valLSeg newRt) mempty
  where
    lt' = applyTag tag lt
    rt' = applyTag tag rt
    newLt = updateRange ql qr f lt'
    newRt = updateRange ql qr f rt'

queryLazySegtree :: (SegAction f a) => Int -> Int -> LazySegtree f a -> a
queryLazySegtree ql qr (LSegLeaf i v)
  | ql <= i && i < qr = v
  | otherwise = mempty
queryLazySegtree ql qr (LSegNode lt rt lb rb v tag)
  | qr <= lb || rb <= ql = mempty
  | ql <= lb && rb <= qr = v
  | otherwise = queryLazySegtree ql qr lt' <> queryLazySegtree ql qr rt'
  where
    lt' = applyTag tag lt
    rt' = applyTag tag rt
