{-# LANGUAGE TupleSections #-}

module MyMonad
  ( sortOnM,
    scanlM,
    findM,
    anyM,
    allM,
    untilM,
  )
where

import Control.Monad (foldM)
import Data.Functor ((<&>))
import Data.List (sortOn)

sortOnM :: (Monad m, Ord b) => (a -> m b) -> [a] -> m [a]
sortOnM f xs = do
  pairs <- mapM (\x -> f x <&> (x,)) xs
  return $ map fst $ sortOn snd pairs

scanlM :: (Monad m) => (b -> a -> m b) -> b -> [a] -> m [b]
scanlM f y xs =
  reverse
    <$> foldM
      ( \acc x -> do
          let y' = head acc
          y'' <- f y' x
          return $ y'' : acc
      )
      [y]
      xs

findM :: (Monad m) => (a -> m Bool) -> [a] -> m (Maybe a)
findM _ [] = return Nothing
findM f (x : xs) = f x >>= \b -> if b then return (Just x) else findM f xs

anyM :: (Monad m) => (a -> m Bool) -> [a] -> m Bool
anyM _ [] = return False
anyM f (x : xs) = f x >>= \b -> if b then return True else anyM f xs

allM :: (Monad m) => (a -> m Bool) -> [a] -> m Bool
allM _ [] = return False
allM f (x : xs) = f x >>= \b -> if b then allM f xs else return False

untilM :: (Monad m) => (a -> m Bool) -> (a -> m a) -> a -> m a
untilM f g x = do
  b <- f x
  if b
    then return x
    else do
      next <- g x
      untilM f g next
