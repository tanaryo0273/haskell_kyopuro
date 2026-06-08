module MyList
  ( isAllSame,
    uniq,
    dropEnd,
    counts,
    splitBy,
    runLength,
  )
where

import Data.List (foldl', group, sort)
import qualified Data.Map.Strict as M

-- | isAllSame xs:
-- | xsの要素が全て同じか判定する
isAllSame :: (Eq a) => [a] -> Bool
isAllSame [] = True
isAllSame (x : xs) = all (== x) xs

-- | uniq xs:
-- | xsのユニークなメンバをsortして返す
uniq :: (Eq a, Ord a) => [a] -> [a]
uniq = map head . group . sort

-- dropEnd n xs:
-- xsの末尾n個を落とす
dropEnd :: Int -> [a] -> [a]
dropEnd n xs = zipWith const xs (drop n xs)

-- counts xs:
-- xsの要素をxとその個数yをmapで返す
counts :: (Ord a, Eq a) => [a] -> M.Map a Int
counts = foldl' (\accmap x -> M.insertWith (+) x 1 accmap) M.empty

-- splitBy p xs:
-- pがFalseであるところで区切って，Trueとなる要素のリストのリストを作る
splitBy :: (a -> Bool) -> [a] -> [[a]]
splitBy _ [] = []
splitBy p xs =
  xs1 : case xs2 of
    [] -> []
    (_ : xs2') -> splitBy p xs2'
  where
    (xs1, xs2) = span p xs

runLength :: (Eq a) => [a] -> [(a, Int)]
runLength = map (\l -> (head l, length l)) . group
