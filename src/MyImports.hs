module MyImports
  ( module Data.List,
    module Control.Monad,
    module Data.Array.IArray,
    module Data.Array.MArray,
    module Data.Array.IO,
    module Data.Array.Unboxed,
    module Data.IORef,
    module Data.Maybe,
    module Data.Bits,
    module Data.Semigroup,
    module Control.Monad.ST,
    module Data.Functor,
    module Data.Bifunctor,
    module Data.Ix,
    module Data.Array.ST,
    module Data.Ord,
  )
where

import Control.Monad (foldM, foldM_, forM_, mapM_, replicateM, unless, when)
import Control.Monad.ST (ST, runST)
import Data.Array.IArray (Array, accumArray, elems, listArray, (!))
import Data.Array.IO (IOArray, IOUArray)
import Data.Array.MArray (getElems, modifyArray', newArray, newListArray, readArray, writeArray)
import Data.Array.ST (STUArray, runSTUArray)
import Data.Array.Unboxed (UArray)
import Data.Bifunctor (bimap)
import Data.Bits (bit, testBit, (.&.), (.^.), (.|.))
import Data.Functor ((<&>))
import Data.IORef (modifyIORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Ix (inRange, range)
import Data.List
import Data.Maybe (fromJust, fromMaybe, isJust, mapMaybe)
import Data.Ord (Down (Down), comparing)
import Data.Semigroup (Max (..), Min (..), Sum (..))
