module BinarySearch (
    search,
) where

import qualified Data.Nat
import Data.Type.Nat

search :: (Nat -> Nat) -> Nat -> [Nat]
search f t = seek (0, t)
  where
    seek (a, b)
        | a > b = []
        | t < f m = seek (a, m - 1)
        | t == f m = [m]
        | otherwise = seek (m + 1, b)
      where
        choose (a, b) = (a + b) `div` 2
        m = choose (a, b)

bound ::(Nat -> Nat) -> Nat -> (Int,Nat)
bound f t
    | t <= f 0 = (-1, 0)
    | otherwise = (b `div` 2, b)
  where
    b = until done (* 2) 1
    done b = t <= f b
