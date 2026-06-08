module MyIO
  ( int,
    ints,
    ints2,
    ints3,
    ints4,
    ints5,
    ints6,
    yn,
    printRow,
    printCol,
  )
where

import qualified Data.ByteString.Char8 as BS
import Data.Char (isSpace)
import Data.List (unfoldr)

int :: IO Int
int = readLn

ints :: IO [Int]
ints = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

ints2 :: IO (Int, Int)
ints2 = do
  [a, b] <- ints
  return (a, b)

ints3 :: IO (Int, Int, Int)
ints3 = do
  [a, b, c] <- ints
  return (a, b, c)

ints4 :: IO (Int, Int, Int, Int)
ints4 = do
  [a, b, c, d] <- ints
  return (a, b, c, d)

ints5 :: IO (Int, Int, Int, Int, Int)
ints5 = do
  [a, b, c, d, e] <- ints
  return (a, b, c, d, e)

ints6 :: IO (Int, Int, Int, Int, Int, Int)
ints6 = do
  [a, b, c, d, e, f] <- ints
  return (a, b, c, d, e, f)

yn :: Bool -> IO ()
yn b = putStrLn $ if b then "Yes" else "No"

printRow :: (Show a) => [a] -> IO ()
printRow xs = putStr $ unlines $ map show xs

printCol :: (Show a) => [a] -> IO ()
printCol xs = putStrLn $ unwords $ map show xs
