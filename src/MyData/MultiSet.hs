{-# LANGUAGE BangPatterns #-}

module MyData.MultiSet
  ( MultiSet,
    emptyMS,
    singletonMS,
    fromListMS,
    insertMS,
    insertNMS,
    deleteMS,
    deleteNMS,
    memberMS,
    notMemberMS,
    lookupMinMS,
    lookupMaxMS,
    lookupLTMS,
    lookupGTMS,
    lookupLEMS,
    lookupGEMS,
    countMS,
    nullMS,
    maxViewMS,
    minViewMS,
    balanceMS,
    foldlMS,
    maxViewNMS,
    minViewNMS,
  )
where

import qualified Data.IntMap.Strict as IM
import Data.List (foldl')
import qualified Data.Map.Strict as M
import Data.Maybe (fromJust, fromMaybe)

data MultiSet a = MultiSet {mMS :: M.Map a Int, sizeMS :: Int}
  deriving (Show)

emptyMS :: MultiSet a
emptyMS = MultiSet M.empty 0

singletonMS :: a -> MultiSet a
singletonMS x = MultiSet (M.singleton x 1) 1

fromListMS :: (Ord a) => [a] -> MultiSet a
fromListMS xs = MultiSet (foldl' (\acc x -> M.insertWith (+) x 1 acc) M.empty xs) (length xs)

insertMS :: (Ord a) => a -> MultiSet a -> MultiSet a
insertMS x (MultiSet m n) = MultiSet (M.insertWith (+) x 1 m) (n + 1)

insertNMS :: (Ord a) => a -> Int -> MultiSet a -> MultiSet a
insertNMS x cnt (MultiSet m n) = MultiSet (M.insertWith (+) x cnt m) (n + cnt)

deleteMS :: (Ord a) => a -> MultiSet a -> MultiSet a
deleteMS x (MultiSet m n) = MultiSet (M.update (\c -> if c == 1 then Nothing else Just (c - 1)) x m) (n - if x `M.member` m then 1 else 0)

deleteNMS :: (Ord a) => a -> Int -> MultiSet a -> MultiSet a
deleteNMS x cnt (MultiSet m n)
  | xCnt == 0 = MultiSet m n
  | xCnt <= cnt = MultiSet (M.delete x m) (n - xCnt)
  | otherwise = MultiSet (M.insert x (xCnt - cnt) m) (n - cnt)
  where
    xCnt = fromMaybe 0 (M.lookup x m)

memberMS :: (Ord a) => a -> MultiSet a -> Bool
memberMS x (MultiSet m _) = x `M.member` m

notMemberMS :: (Ord a) => a -> MultiSet a -> Bool
notMemberMS x (MultiSet m _) = x `M.notMember` m

lookupMinMS :: MultiSet a -> Maybe a
lookupMinMS (MultiSet m _) = fst <$> M.lookupMin m

lookupMaxMS :: MultiSet a -> Maybe a
lookupMaxMS (MultiSet m _) = fst <$> M.lookupMax m

lookupLTMS :: (Ord a) => a -> MultiSet a -> Maybe a
lookupLTMS x (MultiSet m _) = fst <$> M.lookupLT x m

lookupGTMS :: (Ord a) => a -> MultiSet a -> Maybe a
lookupGTMS x (MultiSet m _) = fst <$> M.lookupGT x m

lookupLEMS :: (Ord a) => a -> MultiSet a -> Maybe a
lookupLEMS x (MultiSet m _) = fst <$> M.lookupLE x m

lookupGEMS :: (Ord a) => a -> MultiSet a -> Maybe a
lookupGEMS x (MultiSet m _) = fst <$> M.lookupGE x m

countMS :: (Ord a) => a -> MultiSet a -> Int
countMS x (MultiSet m _) = fromMaybe 0 $ M.lookup x m

nullMS :: MultiSet a -> Bool
nullMS (MultiSet m _) = M.null m

maxViewMS :: (Ord a) => MultiSet a -> Maybe (a, MultiSet a)
maxViewMS ms = lookupMaxMS ms >>= \x -> return (x, deleteMS x ms)

minViewMS :: (Ord a) => MultiSet a -> Maybe (a, MultiSet a)
minViewMS ms = lookupMinMS ms >>= \x -> return (x, deleteMS x ms)

balanceMS :: (Ord a) => (MultiSet a, MultiSet a) -> (MultiSet a, MultiSet a)
balanceMS (small, big) =
  if nullMS small || nullMS big
    then (small, big)
    else
      until
        ( \(csmall, cbig) ->
            let vs = fromJust $ lookupMaxMS csmall; vb = fromJust $ lookupMinMS cbig
             in vs <= vb
        )
        ( \(csmall, cbig) ->
            let (vs, small') = fromJust $ maxViewMS csmall; (vb, big') = fromJust $ minViewMS cbig
             in (insertMS vb small', insertMS vs big')
        )
        (small, big)

foldlMS :: (a -> b -> a) -> a -> MultiSet b -> a
foldlMS f initial (MultiSet m _) = M.foldlWithKey' step initial m
  where
    step acc k = loop acc
      where
        loop !a 0 = a
        loop !a n = loop (f a k) (n - 1)

maxViewNMS :: (Ord a) => Int -> MultiSet a -> ([(a, Int)], MultiSet a)
maxViewNMS = go []
  where
    go acc rest cms@(MultiSet mp m) = case M.lookupMax mp of
      Nothing -> (acc, cms)
      Just (x, cnt) ->
        if rest < cnt
          then ((x, rest) : acc, MultiSet (M.insert x (cnt - rest) mp) (m - rest))
          else go ((x, cnt) : acc) (rest - cnt) (MultiSet (M.delete x mp) (m - cnt))

minViewNMS :: (Ord a) => Int -> MultiSet a -> ([(a, Int)], MultiSet a)
minViewNMS = go []
  where
    go acc rest cms@(MultiSet mp m) = case M.lookupMin mp of
      Nothing -> (acc, cms)
      Just (x, cnt) ->
        if rest < cnt
          then ((x, rest) : acc, MultiSet (M.insert x (cnt - rest) mp) (m - rest))
          else go ((x, cnt) : acc) (rest - cnt) (MultiSet (M.delete x mp) (m - cnt))
