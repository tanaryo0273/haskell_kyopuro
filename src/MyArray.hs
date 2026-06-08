module MyArray (listArray0idx, listArray1idx) where

import Data.Array.IArray (IArray, listArray)

-- array構築
listArray0idx :: (IArray a e) => [e] -> a Int e
listArray0idx xs = listArray (0, length xs - 1) xs

listArray1idx :: (IArray a e) => [e] -> a Int e
listArray1idx xs = listArray (1, length xs) xs
