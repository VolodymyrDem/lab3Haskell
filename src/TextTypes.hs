module TextTypes where

import Data.Char (isSpace, isPunctuation)

type Symbol = Char
type TextWord = String
type Sentence = [TextWord]
type Delimiter = Char

normalizeSpaces :: String -> String
normalizeSpaces = unwords . words

isDelimiter :: Symbol -> Bool
isDelimiter c = c `elem` ".!?;:,"

isSentenceEnd :: Symbol -> Bool
isSentenceEnd c = c `elem` ".!?"

extractWords :: String -> [TextWord]
extractWords text = 
    let normalized = normalizeSpaces text
        cleanWord = filter (\c -> not (isPunctuation c) && not (isSpace c))
    in filter (not . null) $ map cleanWord $ words normalized

splitIntoSentences :: String -> [Sentence]
splitIntoSentences text = 
    let normalized = normalizeSpaces text
        sentences = splitBySentenceEnd normalized
    in filter (not . null) sentences

splitBySentenceEnd :: String -> [Sentence]
splitBySentenceEnd [] = []
splitBySentenceEnd text = 
    case break isSentenceEnd text of
        ([], []) -> []
        (sentence, []) -> [extractWords sentence]
        (sentence, _:rest) -> 
            let sentenceWords = extractWords sentence
            in if null sentenceWords
               then splitBySentenceEnd rest
               else sentenceWords : splitBySentenceEnd rest

toLowerWord :: TextWord -> TextWord
toLowerWord = map toLowerChar
  where
    toLowerChar c 
        | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
        | c >= 'А' && c <= 'Я' = toEnum (fromEnum c + 32)
        | c == 'Ё' = 'ё'
        | c == 'Є' = 'є'
        | c == 'І' = 'і'
        | c == 'Ї' = 'ї'
        | otherwise = c
