module MyTupple
  ( addT,
    printT,
  )
where

addT :: (Num a, Num b) => (a, b) -> (a, b) -> (a, b)
addT (x, y) (z, w) = (x + z, y + w)

printT :: (Show a, Show b) => (a, b) -> IO ()
printT (x, y) = putStrLn $ show x ++ " " ++ show y
