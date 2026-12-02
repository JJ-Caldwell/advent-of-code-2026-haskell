module Main where

import Data.List (sort)

data Colour = O | Y | G | B | V | R
    deriving (Show, Eq, Enum)

charToColour :: Char -> Colour
charToColour 'r' = R
charToColour 'o' = O
charToColour 'y' = Y
charToColour 'g' = G
charToColour 'b' = B
charToColour 'v' = V

strToColours :: String -> [Colour]
strToColours (c:cs) = charToColour c : strToColours cs
strToColours "" = []

getDistanceSingle :: Colour -> Colour -> Int
getDistanceSingle col1 col2 = if fromEnum col1 < fromEnum col2 then
     fromEnum col2 - fromEnum col1 else
         fromEnum col2 - fromEnum col1 + 6

getDistanceList :: Colour -> [Colour] -> Int
getDistanceList curr (i:is) = getDistanceSingle curr i + getDistanceList i is
getDistanceList _ [] = 0

task4 :: String -> Int
task4 = (getDistanceList R) . map (toEnum . negate) . sort . (map (negate . fromEnum) . strToColours)

main :: IO()
main = do
    input <- getLine
    print (task4 input)