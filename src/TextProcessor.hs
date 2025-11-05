module TextProcessor where

import TextTypes
import Data.List (nub, intersect)
import qualified Data.Map as Map

uniqueWords :: Sentence -> [TextWord]
uniqueWords sentence = nub $ map toLowerWord sentence

haveSameWords :: Sentence -> Sentence -> Bool
haveSameWords s1 s2 = 
    let words1 = uniqueWords s1
        words2 = uniqueWords s2
    in not $ null $ intersect words1 words2

findSentencesWithSameWords :: Sentence -> [Sentence] -> [Sentence]
findSentencesWithSameWords target sentences = 
    filter (\s -> s /= target && haveSameWords target s) sentences

buildSentenceGraph :: [Sentence] -> Map.Map Int [Int]
buildSentenceGraph sentences = 
    Map.fromList $ zip [0..] $ map (\i -> findConnected i) [0..length sentences - 1]
  where
    findConnected i = 
        [j | j <- [0..length sentences - 1], 
             i /= j, 
             haveSameWords (sentences !! i) (sentences !! j)]

findMaxSentencesWithCommonWords :: [Sentence] -> [[Sentence]]
findMaxSentencesWithCommonWords sentences = 
    let wordToSentences = buildWordIndex sentences
        groups = Map.elems wordToSentences
        maxSize = maximum $ 0 : map length groups
    in filter (\g -> length g == maxSize) groups

buildWordIndex :: [Sentence] -> Map.Map TextWord [Sentence]
buildWordIndex sentences = 
    foldr addSentence Map.empty sentences
  where
    addSentence sentence acc =
        foldr (\word m -> Map.insertWith (++) word [sentence] m) 
              acc 
              (uniqueWords sentence)

findMaxSentencesWithSameWords :: String -> (Int, [(TextWord, [[TextWord]])])
findMaxSentencesWithSameWords text = 
    let sentences = splitIntoSentences text
        wordIndex = buildWordIndex sentences
        wordFrequencies = Map.toList $ Map.map length wordIndex
        maxFreq = maximum $ 0 : map snd wordFrequencies
        bestWords = [word | (word, freq) <- wordFrequencies, freq == maxFreq]
        bestWordsWithSentences = [(word, maybe [] id (Map.lookup word wordIndex)) | word <- bestWords]
    in (maxFreq, bestWordsWithSentences)

formatResult :: (Int, [(TextWord, [[TextWord]])]) -> String
formatResult (count, wordsWithSentences) =
    "Найбільша кількість речень з однаковими словами: " ++ show count ++ "\n\n" ++
    concatMap formatWordGroup wordsWithSentences
  where
    formatWordGroup (word, sentences) =
        "Слово: \"" ++ word ++ "\" (" ++ show (length sentences) ++ " речень)\n" ++
        "Речення:\n" ++
        unlines (map (\(i, s) -> "  " ++ show i ++ ". " ++ unwords s) (zip [1..] sentences)) ++
        "\n"
