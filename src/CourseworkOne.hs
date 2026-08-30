module CourseworkOne where

import Backwords.Types
import Backwords.WordList
import Data.Char
import Data.List
import Data.Maybe (fromJust, isJust, isNothing) -- For handling the Maybe types at the end
import Data.Ratio

--------------------------------------------------------------------------------
-- This file is your complete submission for the first coursework of CS141.
--
-- USER ID: 5594066
--
-- Before starting on this file, ensure that you have read the specification IN
-- ITS ENTIRETY and that you understand everything that is required from a good
-- solution.
--------------------------------------------------------------------------------

-- Ex. 1:
-- Read the spec to find out what goes here.

-- I typically use one-length characters to denote a char or int, 
-- and xs,ys,zs,cs... for strings and lists, and xss... for 2d lists

instance Display Char where
  -- display c = ""
  display c = "+---+\n| " ++ [toUpper c] ++ " |\n+---+"

-- Ex. 2:
-- Read the spec to find out what goes here.
instance Display String where
  display :: String -> String
  display "" = ""
  display xs = concat $ top ++ ["\n"] ++ xs' ++ ["\n"] ++ top
    where
      n = length xs
      top = intersperse " " $ replicate n "+---+" -- The floor and ceiling pieces
      xs' = intersperse " " $ map (\x -> "| " ++ [toUpper x] ++ " |") xs 

-- Ex. 3:
-- Determine if a word is valid.

-- I will implement a binary search since allWords is ordered
-- Turns out that elem is faster than my implementation
isValidWord :: String -> Bool
isValidWord xs = map toLower xs `elem` allWords


-- isValidWord xs = binFind allWords $ map toLower xs
-- Now unused
binFind :: (Ord a) => [a] -> a -> Bool
binFind [] _ = False
binFind xs x
  | x < z     = binFind ys x
  | x > z     = binFind zs x
  | otherwise = True
  where
    n = length xs `div` 2
    (ys, z:zs) = splitAt n xs


-- Ex. 4:
-- Determine the points value of a letter.
letterValue :: Char -> Int
letterValue x
  | x' `elem` "AEILNORSTU" = 1
  | x' `elem` "DG"         = 2
  | x' `elem` "BCMP"       = 3
  | x' `elem` "FHVWY"      = 4
  | x' `elem` "K"          = 5
  | x' `elem` "XJ"         = 8
  | x' `elem` "QZ"         = 10
  | otherwise              = 0
  where
    x' = toUpper x

-- Ex. 5:
-- Score a word according to the Backwords scoring system.

-- No checking if the word is in allWords
-- There is now checking to ensure that input is all alphabetical
scoreWord :: String -> Int
scoreWord ""     = 0 
scoreWord (x:xs) = 
  if not $ all isAlpha (x:xs) 
    then 0
  else letterValue x + scoreWord' xs
    where
      -- Auxiliary function handles the doubling aspect
      scoreWord' []     = 0 
      scoreWord' (y:ys) = 2 * (letterValue y + scoreWord' ys)


-- Ex. 6:
-- Get all words that can be formed from the given letters.

-- My approach will be a brute force approach
-- Find all combinations for all lengths, then filter for the real words
-- This was very slow and memory inefficient, wouldn't work at all for q10
---------------------------------------------------------------------------
-- possibleWords :: [Char] -> [String]
-- possibleWords xs = filter isValidWord ys
--     where
--         xs' = map toLower xs
--         ss  = subsequences xs'
--         ys  = nub $ concatMap permutations ss -- 0.18 for ex.2
-------------------------------------------------------------------------

-- Will now filter from allWords since at least that is a fixed length
possibleWords :: [Char] -> [String]
possibleWords xs = filter (hasValidLetters $ map toLower xs) allWords

-- Checks if the first arg can be made from letters in the second arg
hasValidLetters :: [Char] -> [Char] -> Bool
hasValidLetters _ [] = True
hasValidLetters xs (c:cs)
  | c `elem` xs = hasValidLetters (delete c xs) cs
  | otherwise   = False

-- Ex. 7:
-- Given a set of letters, find the highest scoring word that can be formed from them.
-- I think foldr makes sense here, or maximum map ...
bestWord :: [Char] -> Maybe String
bestWord xs = foldr maxByScore Nothing (possibleWords xs)


-- Returns largest scoring input
maxByScore :: String -> Maybe String -> Maybe String
maxByScore x Nothing = Just x
maxByScore x (Just y)
  | scoreWord x < scoreWord y = Just y
  | otherwise                 = Just x

-- Ex. 8:
-- Given a list of letters and a word, mark as used all letters that appear in the word.
useTiles :: [Char] -> String -> [Tile]
useTiles [] _ = [] -- No more letters to assign a status to
useTiles (x:xs) ws
  | x `notElem` ws = Unused x : useTiles xs ws
  | otherwise      = Used   x : useTiles xs ws'
  where
    ws' = delete x ws -- This removes only the first occurence

-- Ex. 9:
-- Given a nonempty bag of possible letters as a list, return the chance of drawing
-- each letter.

-- Need to find frequency of each char
-- Either using acc or maybe have longer count function
bagDistribution :: [Char] -> [(Char, Rational)]
bagDistribution [] = []
bagDistribution xs = map rationalise $ getFrequencies [] xs
  where
    n = toRational $ length xs
    rationalise (a, b) = (a, toRational b / n)

    -- Still have to go through xs for each character...
    -- Could improve but no need right now
    getFrequencies :: [Char] -> [Char] -> [(Char, Int)]
    getFrequencies acc [] = []
    getFrequencies acc (c:cs)
      | c `notElem` acc = (c, count c xs) : getFrequencies (c:acc) cs
      | otherwise       =                   getFrequencies    acc  cs


-- Generic counting functions, self-explanatory
count :: Char -> [Char] -> Int
count c xs = length $ filter (== c) xs

countStr :: [Char] -> [Char] -> Int
countStr []     _  = 0
countStr (c:cs) xs = count c xs + countStr cs xs


-- Ex. 10:
-- Write an AI which plays the Backwords game as well as possible.

-- Approach: I will begin by creating chooseWord
-- I will start by using up throwaway letters if I can't get enough points
-- Then, I will use bestMove once it is worth enough points
-- From looking in the initialBag, there are intially so many vowels
aiMove :: [Char] -> [Char] -> Move
aiMove bag curr =
  if length curr < 9
    then chooseTile bag curr
  else chooseWord curr

-- Letters worth 3 or more points
threePlusLetters :: [Char]
threePlusLetters = "FHVWYKXJQZBCMP"

fourPlusLetters :: [Char]
fourPlusLetters = "FHVWYKXJQZ"

-- Get prob of getting the given letters from the bag
getProbOf :: [Char] -> [(Char, Rational)] -> Rational
getProbOf cs dist = sum $ map snd filteredDist
  where
    filteredDist = filter (\(c, _) -> c `elem` cs) dist

-- Approach:
-- If we currently have less than n vowels, AND there are enough vowels left, get a vowel
-- (This is so we don't use up all of our vowels at the start)
-- And if we have more than m vowels, get a consonant

-- I will experiment with the case of n <= vowelCount <= m:
-- Let A be event we get a vowel
-- Let B be event we get a consonant
-- Let C be event we get a k+ point letter
-- \Omega is partitioned into A and B, and C is subset of B
-- If P(C|B) = P(C)/P(B) is great enough, get a consonant and hope for a big point letter
-- Otherwise, I'm not sure. I think for now, choose one to make the bag as balanced as possible
-- Perhaps I could add more vowels if I only have 1 unique vowel

-- I initially had a lot more parameters, but I was struggling to optimise them
-- And I didn't see much improvement anyways
-- I would like to have experimented further with checking the conditional probabitlity
-- Or checking the placement of the big point letters were towards the end.
chooseTile :: [Char] -> [Char] -> Move
chooseTile bag curr
  | vowelProb     == 0 = TakeConsonant -- Forced
  | consonantProb == 0 =     TakeVowel -- Forced
  | currNPlusCount > 1 =     TakeVowel  
  | currVowelCount < 4 =     TakeVowel
  | currVowelCount > 4 = TakeConsonant
  | otherwise          = TakeConsonant
  where
    dist = bagDistribution bag

    vowelProb = getProbOf vowels dist
    consonantProb = 1 - vowelProb
    threePlusProb = getProbOf threePlusLetters dist

    currNPlusCount = countStr threePlusLetters curr
    currVowelCount = countStr vowels curr
    --currDistinctVowelCount = length $ nub $ filter (`elem` vowels ) curr


-- I think for now I will do the following:
-- I want to create a function that will determine some word is at worst 50 points
-- As running bestWord would be long.
-- (Bit hard to create this function efficiently, so will try to improve bestWord)
-- If such a word exists, play it
-- Else, Try to find a word that doesn't use the big point letters
-- If such a word exists, play it
-- Else, Just play the best word from before to keep the game going

chooseWord :: [Char] -> Move
chooseWord curr
  | length curr < 9   = error "Shouldn't occur as per spec"
  | isNothing maxWord = error "Shouldn't occur as per spec"
  | scoreWord (fromJust maxWord) > 50 = PlayWord (fromJust   maxWord)
  | isNothing cheapWord               = PlayWord (fromJust   maxWord)
  | otherwise                         = PlayWord (fromJust cheapWord)
  where
    maxWord = bestWord curr
    currMinusNPlus = filter (`notElem` threePlusLetters) curr
    cheapWord = bestWord currMinusNPlus
