module Main where

import Data.List (sortOn, group, sort)

task2 :: String -> Int
task2 = tupleProduct . take 3 . sortOn snd . map (groupToTuple). group . sort . map(readInt) . lines 

tupleProduct :: [(Int, Int)] -> Int
tupleProduct (x:xs) = fst x * tupleProduct xs
tupleProduct [] = 1

groupToTuple :: [Int] -> (Int, Int)
groupToTuple (x:xs) = (x, length (x:xs))

readInt :: String -> Int
readInt x = read x


main :: IO()
main = do
    input <- getContents
    print (task2 input)