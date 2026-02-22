{-# LANGUAGE ExistentialQuantification #-}

module Main where

import BinarySearch (search)
import Data.Array as Array
import RandomAccessList
import SymmetricList

-- import Distribution.Compat.Lens (_1)

-- Define two functions
addTwo :: Int -> Int
addTwo x = x + 2

multiplyByThree :: Int -> Int
multiplyByThree x = x * 3

-- Combine the functions using function composition
addTwoAndMultiplyByThree :: Int -> Int
addTwoAndMultiplyByThree = multiplyByThree . addTwo

-- Data.Array examples
arrayExamples :: IO ()
arrayExamples = do
  -- 1. Create an array using listArray
  putStrLn "=== Array Examples ==="
  -- Create an array with indices (1..5)
  let arr1 = listArray (1, 5) [10, 20, 30, 40, 50]
  putStrLn $ "arr1: " ++ show (Array.elems arr1)
  putStrLn $ "arr1!3 = " ++ show (arr1 Array.! 3) -- Access element at index 3

  -- 2. Create an array with zero-based indexing
  let arr2 = listArray (0, 4) [1, 2, 3, 4, 5]
  putStrLn $ "arr2!0 = " ++ show (arr2 Array.! 0)

  -- 3. Array bounds
  putStrLn $ "bounds of arr1: " ++ show (Array.bounds arr1)

  -- 4. Update an array (immutable - creates new array)
  let arr3 = arr1 Array.// [(2, 99)] -- Update index 2 to 99
  putStrLn $ "arr3 (updated): " ++ show (Array.elems arr3)
  putStrLn $ "arr1 (unchanged): " ++ show (Array.elems arr1)

  -- 5. Array operations
  putStrLn $ "indices of arr1: " ++ show (Array.indices arr1)
  putStrLn $ "size of arr1: " ++ show (rangeSize (Array.bounds arr1))

  -- 6. Create array using array function with associations
  let arr4 = array (0, 3) [(0, 'a'), (1, 'b'), (2, 'c'), (3, 'd')]
  putStrLn $ "char array: " ++ show (Array.elems arr4)

  -- 7. Accumulation array
  let arr5 = accumArray (+) 0 (1, 3) [(1, 5), (2, 3), (1, 2), (3, 1)]
  putStrLn $ "accumulated array: " ++ show (Array.elems arr5)

  putStrLn ""

-- Usage example
main :: IO ()
main = do
  let result = addTwoAndMultiplyByThree 5
  print result -- This will print 21 (5 + 2 = 7, 7 * 3 = 21)

  -- Run array examples
  arrayExamples
