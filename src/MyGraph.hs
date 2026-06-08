{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

module MyGraph
  ( buildG,
    buildDG,
    buildWG,
    buildWDG,
    bfs,
    bfsMap,
    bfs01,
    dijkstra,
    warshallFloyd,
    components,
    scc,
    detectCycleUndirected,
  )
where

import Control.Monad (foldM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Array.IArray (Array, Ix (range), accumArray)
import Data.Array.ST
  ( Ix (range),
    MArray (newArray),
    STUArray,
    readArray,
    runSTUArray,
    writeArray,
  )
import Data.Array.Unboxed (Array, Ix (range), UArray, accumArray)
import Data.List (foldl')
import qualified Data.Map.Strict as M
import Data.Sequence (ViewL (EmptyL, (:<)), viewl, (<|), (|>))
import qualified Data.Sequence as Seq
import MyData.MultiSet
  ( deleteMS,
    fromListMS,
    insertMS,
    lookupMinMS,
  )
import MyData.UnionFind (isSameUF, newUF, unionUF)
import MyUtil (unreachable)

buildG :: (Ix i) => (i, i) -> [(i, i)] -> Array i [i]
buildG bound edges = accumArray @Array (flip (:)) [] bound $ concatMap (\(x, y) -> [(x, y), (y, x)]) edges

buildDG :: (Ix i) => (i, i) -> [(i, i)] -> Array i [i]
buildDG = accumArray @Array (flip (:)) []

buildWG :: (Ix i) => (i, i) -> [(i, i, Int)] -> Array i [(i, Int)]
buildWG bound edges = accumArray @Array (flip (:)) [] bound $ concatMap (\(x, y, z) -> [(x, (y, z)), (y, (x, z))]) edges

buildWDG :: (Ix i) => (i, i) -> [(i, i, Int)] -> Array i [(i, Int)]
buildWDG idxBound edges = accumArray @Array (flip (:)) [] idxBound $ map (\(x, y, z) -> (x, (y, z))) edges

bfs :: (Ix i) => (i -> [i]) -> (i, i) -> [i] -> UArray i Int
bfs gr (s, e) starts = runSTUArray $ do
  dist <- newArray (s, e) maxBound
  forM_ starts $ \start -> writeArray dist start 0
  let loop que' = case viewl que' of
        EmptyL -> return ()
        cv :< que -> do
          cvd <- readArray dist cv
          nque <-
            foldM
              ( \accq nv -> do
                  nvd <- readArray dist nv
                  if nvd == maxBound
                    then do
                      writeArray dist nv (cvd + 1)
                      return $! accq |> nv
                    else return accq
              )
              que
              (gr cv)
          loop nque
  loop (Seq.fromList starts)
  return dist

bfsMap :: (Ord a) => (a -> [a]) -> [a] -> M.Map a Int
bfsMap graph starts = fst $ until (Seq.null . snd) step (M.fromList (map (,0) starts), Seq.fromList starts)
  where
    step (cDist, cQue) = case viewl cQue of
      EmptyL -> unreachable
      cv :< nQueInit ->
        let cvd = cDist M.! cv
         in foldl'
              ( \(accDist, accQue) nv -> case M.lookup nv accDist of
                  Just _ -> (accDist, accQue)
                  Nothing -> (M.insert nv (cvd + 1) accDist, accQue |> nv)
              )
              (cDist, nQueInit)
              (graph cv)

bfs01 :: forall i. (Ix i) => (i -> [(i, Bool)]) -> (i, i) -> [i] -> UArray i Int
bfs01 gr (s, e) starts = runSTUArray $ do
  dist <- newArray (s, e) maxBound
  kakutei <- newArray (s, e) False :: ST s (STUArray s i Bool)
  forM_ starts $ \start -> writeArray dist start 0
  let loop que = case viewl que of
        EmptyL -> return ()
        cv :< que' -> do
          f <- readArray kakutei cv
          if f
            then loop que'
            else do
              writeArray kakutei cv True
              cvd <- readArray dist cv
              nque <-
                foldM
                  ( \accque (nv, b) -> do
                      nvd <- readArray dist nv
                      let nvd' = cvd + if b then 1 else 0
                      if nvd > nvd'
                        then do
                          writeArray dist nv nvd'
                          return $! if b then accque |> nv else nv <| accque
                        else return accque
                  )
                  que'
                  (gr cv)
              loop nque
  loop (Seq.fromList starts)
  return dist

dijkstra :: forall i. (Ix i) => (i -> [(i, Int)]) -> (i, i) -> [i] -> UArray i Int
dijkstra gr (s, e) starts = runSTUArray $ do
  dist <- newArray (s, e) maxBound
  kakutei <- newArray (s, e) False :: ST s (STUArray s i Bool)
  let loop pque = case lookupMinMS pque of
        Just (cd, cur) -> do
          let npque' = deleteMS (cd, cur) pque
          f <- readArray kakutei cur
          if f
            then loop npque'
            else do
              writeArray kakutei cur True
              let step cpque (nex, d) = do
                    cnd <- readArray dist nex
                    if cnd > cd + d
                      then do
                        writeArray dist nex (cd + d)
                        return (insertMS (cd + d, nex) cpque)
                      else do
                        return cpque
              npque <- foldM step npque' (gr cur)
              loop npque
        Nothing -> return ()
  forM_ starts $ \i -> writeArray dist i 0
  loop (fromListMS (map (0,) starts))
  return dist

-- edgesは無向の場合((a,b),c)も((b,a),c)も入れなきゃダメ
warshallFloyd :: forall i. (Ix i) => (i, i) -> [((i, i), Int)] -> UArray (i, i) Int
warshallFloyd idxBound@(s, e) edges = runSTUArray $ do
  ret <- newArray ((s, s), (e, e)) maxBound :: ST s (STUArray s (i, i) Int)
  forM_ edges $ \((u, v), w) -> writeArray ret (u, v) w
  forM_ (range idxBound) $ \k -> forM_ (range idxBound) $ \i -> forM_ (range idxBound) $ \j -> do
    path1 <- readArray ret (i, k)
    path2 <- readArray ret (k, j)
    curPath <- readArray ret (i, j)
    when (path1 /= maxBound && path2 /= maxBound && path1 + path2 < curPath) $ writeArray ret (i, j) (path1 + path2)
  return ret

-- 帰りがけdfs(seen付き,前が最新)
postOrderDFS' :: forall i s. (Ix i) => (i -> [i]) -> STUArray s i Bool -> i -> ST s [i]
postOrderDFS' gr seen start = do
  let step cur nv = do
        f <- readArray seen nv
        if f
          then return cur
          else do
            writeArray seen nv True
            nex <- dfs cur nv
            return $ nv : nex
      dfs cur cv = foldM step cur (gr cv)
  writeArray seen start True
  (start :) <$> dfs [] start

-- 帰りがけdfs,前が最新
postOrderDFS :: forall i. (Ix i) => (i -> [i]) -> (i, i) -> i -> [i]
postOrderDFS gr idxBounds start = runST $ do
  seen <- newArray idxBounds False :: ST s (STUArray s i Bool)
  postOrderDFS' gr seen start

-- 無向グラフの連結成分分解
components :: forall i. (Ix i) => (i -> [i]) -> (i, i) -> [[i]]
components graph idxBounds = runST $ do
  seen <- newArray idxBounds False :: ST s (STUArray s i Bool)
  foldM
    ( \acc v -> do
        isSeen <- readArray seen v
        if isSeen then return acc else (: acc) <$> postOrderDFS' graph seen v
    )
    []
    (range idxBounds)

-- 有向グラフの双方向連結成分分解
scc :: forall i. (Ix i) => (i -> [i]) -> (i -> [i]) -> (i, i) -> [[i]]
scc gr grRev idxBounds = runST $ do
  seen <- newArray idxBounds False :: ST s (STUArray s i Bool)
  order <-
    foldM
      ( \acc i -> do
          f <- readArray seen i
          if f then return acc else (: acc) <$> postOrderDFS' gr seen i
      )
      []
      (range idxBounds)
  forM_ (range idxBounds) $ \i -> writeArray seen i False
  let solveOneOrder =
        foldM
          ( \acc' i -> do
              f <- readArray seen i
              if f then return acc' else (: acc') <$> postOrderDFS' grRev seen i
          )
  foldM solveOneOrder [] order

detectCycleUndirected :: (Ix i) => (i, i) -> [(i, i)] -> Bool
detectCycleUndirected idxBound edges = runST $ do
  uf <- newUF idxBound
  foldM
    ( \acc (u, v) -> do
        isConnected <- isSameUF uf u v
        unionUF uf u v
        return $ acc || isConnected
    )
    False
    edges
