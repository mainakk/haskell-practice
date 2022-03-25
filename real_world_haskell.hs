{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use camelCase" #-}

import Data.Char (isControl, isAscii, isDigit)
import Data.Foldable (maximumBy)
import Data.Function (on)
import Data.List (intercalate, transpose, nub, findIndices)
import Data.List.Split (splitWhen)

halveEvens :: [Integer] -> [Integer]

halveEvens ints = map (`div` 2) (filter even ints)

ex_halveEvens =
    [ halveEvens [] == []
    , halveEvens [1,2,3,4,5] == [1,2]
    , halveEvens [6,6,6,3,3,3,2,2,2] == [3,3,3,1,1,1]
    ]

safeString :: String -> String

safeString = map (\c -> if isControl c || not (isAscii c) then '_' else c)

ex_safeString =
    [ safeString [] == []
    , safeString "Hello World!" == "Hello World!"
    , safeString "That’s your line:\n" == "That_s your line:_"
    , safeString "🙋.o(“Me Me Me”)" == "_.o(_Me Me Me_)"
    ]

holes :: [a] -> [[a]]

holes l = map (\n -> take (n - 1) l ++ drop n l) [1..length l]

ex_holes =
   [ holes "" == []
   , holes "Hello" == ["ello", "Hllo", "Helo", "Helo", "Hell"]
   ]

longestText :: Show a => [a] -> a

longestText = maximumBy (compare `on` length . show)

ex_longestText =
   [ longestText [True,False] == False
   , longestText [2,4,16,32] == (32::Int)
   , longestText (words "Hello World") == "World"
   , longestText (words "Olá mundo") ==  "Olá"
   ]

adjacents :: [a] -> [(a,a)]

adjacents l = map (\n -> (l !! (n - 1), l !! n)) [1..length l - 1]

ex_adjacents =
   [ adjacents "" == []
   , adjacents [True] == []
   , adjacents "Hello" == [('H','e'),('e','l'),('l','l'),('l','o')]
   ]

commas :: [String] -> String

commas = intercalate ", "

ex_commas =
   [ commas [] == ""
   , commas ["Hello"] == "Hello"
   , commas ["Hello", "World"] == "Hello, World"
   , commas ["Hello", "", "World"] == "Hello, , World"
   , commas ["Hello", "new", "World"] == "Hello, new, World"
   ]

addPolynomials :: [[Integer]] -> [Integer]

addPolynomials intLists = map sum (transpose intLists)

ex_addPolynomials =
   [ addPolynomials [[]] == []
   , addPolynomials [[0, 1], [1, 1]] == [1, 2]
   , addPolynomials [[0, 1, 5], [7, 0, 0], [-2, -1, 5]] == [5, 0, 10]
   ]

sumNumbers :: String -> Integer

sumNumbers s = sum (map read (filter (not . null) (splitWhen (not . isDigit) s)))

ex_sumNumbers =
   [ sumNumbers "" == 0
   , sumNumbers "Hello world!" == 0
   , sumNumbers "a1bc222d3f44" == 270
   , sumNumbers "words0are1234separated12by3integers45678" == 46927
   , sumNumbers "000a." == 0
   , sumNumbers "0.00a." == 0
   ]

testResults :: [(String, [Bool])]
testResults = [ ("halveEvens",      ex_halveEvens)
              , ("safeString",      ex_safeString)
              , ("holes",           ex_holes)
              , ("longestText",     ex_longestText)
              , ("adjacents",       ex_adjacents)
              , ("commas",          ex_commas)
              , ("addPolynomials",  ex_addPolynomials)
              , ("sumNumbers",      ex_sumNumbers)
              ]

formatTests :: [(String, [Bool])] -> String

formatTest :: String -> [Bool] -> String

formatTest name res
   | and res = name ++ ": " ++ show resSuccessLength ++ "/" ++ show resLength ++ " successful tests\n"
   | not (or res) = name ++ ": All " ++ show resLength ++ " tests failed.\n"
   | otherwise = name ++ ": " ++ show resSuccessLength ++ "/" ++ show resLength ++ " successful tests. Failing tests: " ++ failedStr ++ "\n"
      where
         resLength = length res
         resSuccessLength = length (filter id res)
         resFailureLength = resLength - resSuccessLength
         failedIndices = map succ (findIndices not res)
         failedStr = intercalate ", " (map show (init failedIndices)) ++ " and " ++ show (last failedIndices)

formatTests = concatMap (uncurry formatTest)

wordCount :: String -> String

wordCount text =
   "Number of lines: " ++ show lineCount ++ "\n" ++
   "Number of empty lines: " ++ show emptyLineCount ++ "\n" ++
   "Number of words: " ++ show wordCount ++ "\n" ++
   "Number of unique words: " ++ show uniqueWordCount ++ "\n" ++
   "Number of words followed by themselves: " ++ show repeatedWordCount ++ "\n" ++
   "Length of the longest line: " ++ show longestLineLength
      where
         lines_ = lines text
         lineCount = length lines_
         emptyLineCount = length (filter null lines_)
         words_ = words text
         wordCount = length words_
         uniqueWordCount = length (nub words_)
         repeatedWordCount = length (filter (uncurry (==)) (adjacents words_))
         longestLineLength = maximumBy (compare `on` length) lines_

main :: IO ()
main = interact wordCount
