module Main where

import Data.Set as Set

newtype SideOfSquare = MkSide (Hash, Hash)

newtype Hash = MkHash (Int, Int)
    deriving (Eq)

newtype Line = MkLine (Int, String)

getHashXValuesPreSum :: Int -> [Int] -> [[Int]]
getHashXValuesPreSum 0 _ = []
getHashXValuesPreSum len ints = Prelude.take len ints : getHashXValuesPreSum (len - 1) ints

getHashXValues :: String -> [Int]
getHashXValues line = [(sum ints) | ints <- getHashXValuesPreSum (length (getHashXDifferences line)) (getHashXDifferences line)]

getHashXDifferences :: String -> [Int]
getHashXDifferences line = case findNextHashDistance line of
    Nothing          -> []
    (Just distance) -> distance : getHashXDifferences ((reverse . Prelude.take ((length line) - distance) . reverse) line)

findHashesFromLine :: Line -> [Hash]
findHashesFromLine (MkLine (row, line)) = [MkHash (xs, row) | xs <- getHashXValues line]

findNextHashDistance :: String -> Maybe Int
findNextHashDistance ('.':cs) = fmap (+1) (findNextHashDistance cs)
findNextHashDistance ('#':cs) = Just 1
findNextHashDistance [] = Nothing

enumerateStrings :: Int -> [String] -> [Line]
enumerateStrings _ [] = []
enumerateStrings curr (str:strs) = MkLine (curr + 1, str) : enumerateStrings (curr + 1) strs

getHashes :: String -> [Hash]
getHashes grid = Prelude.foldr (++) [] (Prelude.map (findHashesFromLine) (enumerateStrings 0 (lines grid)))

task5 :: String -> Int
task5 input =  
    let hashes = getHashes input
    in length (Prelude.filter (otherTwoHashes hashes) (generatePotentialSquareSides hashes))

generatePotentialSquareSides :: [Hash] -> [SideOfSquare]
generatePotentialSquareSides hashes = [MkSide (hash1, hash2) | hash1@(MkHash(x1,y1)) <- hashes, hash2@(MkHash(x2,y2)) <- hashes, x1 < x2, y1 == y2]
--For Each hash pair in each line, check if the other two points are hashes
otherTwoHashes :: [Hash] -> SideOfSquare -> Bool
otherTwoHashes hashes (MkSide ((MkHash (x1, y1)), (MkHash (x2, y2)))) = 
    any (\hash -> hash == MkHash (x1, y1 - (x2 - x1))) hashes
    && any (\hash -> hash == MkHash (x2, y2 - (x2 - x1))) hashes

main :: IO()
main = do
    input <- getContents
    print (task5 input)