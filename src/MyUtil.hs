module MyUtil
  ( unreachable,
  )
where

unreachable :: a
unreachable = error "unreachable"
