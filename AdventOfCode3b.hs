module Main where

import qualified Data.Set as Set

newtype SideOfSquare = MkSide (Hash, Hash)

newtype Hash = MkHash (Int, Int)
    deriving (Eq, Ord)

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

task6 :: String -> Int
task6 input =
    let hashes = Set.fromList (getHashes input)
        sides = generatePotentialSquareSides hashes
        squareKeys = concatMap (squaresFromSide hashes) sides
    in Set.size (Set.fromList squareKeys)

generatePotentialSquareSides :: Set.Set Hash -> [SideOfSquare]
generatePotentialSquareSides hashes =
    let hashlist = Set.toList hashes
    in [MkSide (hash1, hash2) | hash1@(MkHash(x1,y1)) <- hashlist, hash2@(MkHash(x2,y2)) <- hashlist, x1 < x2, y1 <= y2]
--For Each hash pair in each line, check if the other two points are hashes
squaresFromSide :: Set.Set Hash -> SideOfSquare -> [[Hash]]
squaresFromSide hashes
    (MkSide (h1@(MkHash (x1, y1)), h2@(MkHash (x2, y2)))) =
        let dx = x2 - x1
            dy = y2 - y1

            makeSquare p3 p4
                | Set.member p3 hashes && Set.member p4 hashes =
                    [Set.toAscList (Set.fromList [h1, h2, p3, p4])]
                | otherwise = []

            p3 = MkHash (x1 - dy, y1 + dx)
            p4 = MkHash (x2 - dy, y2 + dx)
            q3 = MkHash (x1 + dy, y1 - dx)
            q4 = MkHash (x2 + dy, y2 - dx)
        in makeSquare p3 p4 ++ makeSquare q3 q4

main :: IO()
main = do
    input <- getContents
    print (task6 input)