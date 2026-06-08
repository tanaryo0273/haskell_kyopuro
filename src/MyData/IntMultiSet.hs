{-# LANGUAGE BangPatterns #-}

module MyData.IntMultiSet
  ( IntMultiSet,
    emptyIMS,
    singletonIMS,
    fromListIMS,
    insertIMS,
    insertNIMS,
    deleteIMS,
    deleteNIMS,
    memberIMS,
    notMemberIMS,
    lookupMinIMS,
    lookupMaxIMS,
    lookupLTIMS,
    lookupGTIMS,
    lookupLEIMS,
    lookupGEIMS,
    countIMS,
    nullIMS,
    maxViewIMS,
    minViewIMS,
    balanceIMS,
    foldlIMS,
    maxViewNIMS,
    minViewNIMS,
  )
where

import qualified Data.IntMap.Strict as IM
import Data.List (foldl')
import Data.Maybe (fromJust, fromMaybe)

data IntMultiSet = IntMultiSet {imIMS :: !(IM.IntMap Int), sizeIMS :: {-# UNPACK #-} !Int}
  deriving (Show)

emptyIMS :: IntMultiSet
emptyIMS = IntMultiSet IM.empty 0

singletonIMS :: Int -> IntMultiSet
singletonIMS x = IntMultiSet (IM.singleton x 1) 1

fromListIMS :: [Int] -> IntMultiSet
fromListIMS xs = IntMultiSet (foldl' (\acc x -> IM.insertWith (+) x 1 acc) IM.empty xs) (length xs)

insertIMS :: Int -> IntMultiSet -> IntMultiSet
insertIMS x (IntMultiSet m n) = IntMultiSet (IM.insertWith (+) x 1 m) (n + 1)

insertNIMS :: Int -> Int -> IntMultiSet -> IntMultiSet
insertNIMS x cnt (IntMultiSet m n) = IntMultiSet (IM.insertWith (+) x cnt m) (n + cnt)

deleteIMS :: Int -> IntMultiSet -> IntMultiSet
deleteIMS x (IntMultiSet m n) = IntMultiSet (IM.update (\c -> if c == 1 then Nothing else Just (c - 1)) x m) (n - if x `IM.member` m then 1 else 0)

deleteNIMS :: Int -> Int -> IntMultiSet -> IntMultiSet
deleteNIMS x cnt (IntMultiSet m n)
  | xCnt == 0 = IntMultiSet m n
  | xCnt <= cnt = IntMultiSet (IM.delete x m) (n - xCnt)
  | otherwise = IntMultiSet (IM.insert x (xCnt - cnt) m) (n - cnt)
  where
    xCnt = fromMaybe 0 (IM.lookup x m)

memberIMS :: Int -> IntMultiSet -> Bool
memberIMS x (IntMultiSet m _) = x `IM.member` m

notMemberIMS :: Int -> IntMultiSet -> Bool
notMemberIMS x (IntMultiSet m _) = x `IM.notMember` m

lookupMinIMS :: IntMultiSet -> Maybe Int
lookupMinIMS (IntMultiSet m _) = fst <$> IM.lookupMin m

lookupMaxIMS :: IntMultiSet -> Maybe Int
lookupMaxIMS (IntMultiSet m _) = fst <$> IM.lookupMax m

lookupLTIMS :: Int -> IntMultiSet -> Maybe Int
lookupLTIMS x (IntMultiSet m _) = fst <$> IM.lookupLT x m

lookupGTIMS :: Int -> IntMultiSet -> Maybe Int
lookupGTIMS x (IntMultiSet m _) = fst <$> IM.lookupGT x m

lookupLEIMS :: Int -> IntMultiSet -> Maybe Int
lookupLEIMS x (IntMultiSet m _) = fst <$> IM.lookupLE x m

lookupGEIMS :: Int -> IntMultiSet -> Maybe Int
lookupGEIMS x (IntMultiSet m _) = fst <$> IM.lookupGE x m

countIMS :: Int -> IntMultiSet -> Int
countIMS x (IntMultiSet m _) = fromMaybe 0 $ IM.lookup x m

nullIMS :: IntMultiSet -> Bool
nullIMS (IntMultiSet m _) = IM.null m

maxViewIMS :: IntMultiSet -> Maybe (Int, IntMultiSet)
maxViewIMS ims = lookupMaxIMS ims >>= \x -> return (x, deleteIMS x ims)

minViewIMS :: IntMultiSet -> Maybe (Int, IntMultiSet)
minViewIMS ims = lookupMinIMS ims >>= \x -> return (x, deleteIMS x ims)

balanceIMS :: (IntMultiSet, IntMultiSet) -> (IntMultiSet, IntMultiSet)
balanceIMS (small, big) =
  if nullIMS small || nullIMS big
    then (small, big)
    else
      until
        ( \(csmall, cbig) ->
            let vs = fromJust $ lookupMaxIMS csmall; vb = fromJust $ lookupMinIMS cbig
             in vs <= vb
        )
        ( \(csmall, cbig) ->
            let (vs, small') = fromJust $ maxViewIMS csmall; (vb, big') = fromJust $ minViewIMS cbig
             in (insertIMS vb small', insertIMS vs big')
        )
        (small, big)

foldlIMS :: (a -> Int -> a) -> a -> IntMultiSet -> a
foldlIMS f initial (IntMultiSet m _) = IM.foldlWithKey' step initial m
  where
    step acc k = loop acc
      where
        loop !a 0 = a
        loop !a n = loop (f a k) (n - 1)

maxViewNIMS :: Int -> IntMultiSet -> ([(Int, Int)], IntMultiSet)
maxViewNIMS = go []
  where
    go acc rest cims@(IntMultiSet im m) = case IM.lookupMax im of
      Nothing -> (acc, cims)
      Just (x, cnt) ->
        if rest < cnt
          then ((x, rest) : acc, IntMultiSet (IM.insert x (cnt - rest) im) (m - rest))
          else go ((x, cnt) : acc) (rest - cnt) (IntMultiSet (IM.delete x im) (m - cnt))

minViewNIMS :: Int -> IntMultiSet -> ([(Int, Int)], IntMultiSet)
minViewNIMS = go []
  where
    go acc rest cims@(IntMultiSet im m) = case IM.lookupMin im of
      Nothing -> (acc, cims)
      Just (x, cnt) ->
        if rest < cnt
          then ((x, rest) : acc, IntMultiSet (IM.insert x (cnt - rest) im) (m - rest))
          else go ((x, cnt) : acc) (rest - cnt) (IntMultiSet (IM.delete x im) (m - cnt))
