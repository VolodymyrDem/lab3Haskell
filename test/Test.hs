module Main (main) where

import Test.HUnit
import TextTypes
import TextProcessor
import System.Exit (exitFailure, exitSuccess)

testNormalizeSpaces :: Test
testNormalizeSpaces = TestList
    [ "Множинні пробіли" ~: 
        normalizeSpaces "Hello    world" ~?= "Hello world"
    , "Табуляції" ~:
        normalizeSpaces "Hello\t\tworld" ~?= "Hello world"
    , "Змішані пробіли та табуляції" ~:
        normalizeSpaces "Hello \t  \t world" ~?= "Hello world"
    , "Пробіли на початку та в кінці" ~:
        normalizeSpaces "  Hello world  " ~?= "Hello world"
    ]

testSplitIntoSentences :: Test
testSplitIntoSentences = TestList
    [ "Одне речення з крапкою" ~:
        length (splitIntoSentences "Hello world.") ~?= 1
    , "Два речення" ~:
        length (splitIntoSentences "Hello world. How are you?") ~?= 2
    , "Три речення з різними знаками" ~:
        length (splitIntoSentences "Hello! How are you? I am fine.") ~?= 3
    , "Порожній текст" ~:
        splitIntoSentences "" ~?= []
    ]

testExtractWords :: Test
testExtractWords = TestList
    [ "Звичайні слова" ~:
        extractWords "Hello, world!" ~?= ["Hello", "world"]
    , "Слова з розділовими знаками" ~:
        extractWords "Hello; world, friend." ~?= ["Hello", "world", "friend"]
    , "Порожній текст" ~:
        extractWords "" ~?= []
    ]

testToLowerWord :: Test
testToLowerWord = TestList
    [ "Англійські літери" ~:
        toLowerWord "HELLO" ~?= "hello"
    , "Кирилиця" ~:
        toLowerWord "ПРИВІТ" ~?= "привіт"
    , "Змішаний регістр" ~:
        toLowerWord "HeLLo" ~?= "hello"
    , "Вже в нижньому регістрі" ~:
        toLowerWord "hello" ~?= "hello"
    ]

testHaveSameWords :: Test
testHaveSameWords = TestList
    [ "Є спільні слова" ~:
        haveSameWords ["Hello", "world"] ["world", "peace"] ~?= True
    , "Немає спільних слів" ~:
        haveSameWords ["Hello", "world"] ["goodbye", "friend"] ~?= False
    , "Однакові речення" ~:
        haveSameWords ["Hello", "world"] ["Hello", "world"] ~?= True
    ]

testFindMaxSentences :: Test
testFindMaxSentences = TestList
    [ "Тест з одним домінуючим словом" ~:
        let text = "Python є мовою. Python популярний. Python легкий. Java теж мова."
            (maxCount, _) = findMaxSentencesWithSameWords text
        in maxCount ~?= 3
    
    , "Тест з двома словами однакової частоти - максимум" ~:
        let text = "Java швидка. Python швидкий. Java потужна. Python простий."
            (maxCount, _) = findMaxSentencesWithSameWords text
        in maxCount ~?= 2
    
    , "Тест з двома словами однакової частоти - кількість слів" ~:
        let text = "Java швидка. Python швидкий. Java потужна. Python простий."
            (_, wordsWithSents) = findMaxSentencesWithSameWords text
        in length wordsWithSents ~?= 2
    
    , "Порожній текст - максимум" ~:
        let (maxCount, _) = findMaxSentencesWithSameWords ""
        in maxCount ~?= 0
    
    , "Порожній текст - список слів" ~:
        let (_, wordsWithSents) = findMaxSentencesWithSameWords ""
        in wordsWithSents ~?= []
    ]

testRealFile1 :: Test
testRealFile1 = TestCase $ do
    content <- readFile "test_single.txt"
    let (maxCount, wordsWithSents) = findMaxSentencesWithSameWords content
    assertEqual "test_single.txt: python має бути в 10 реченнях" 10 maxCount
    assertEqual "test_single.txt: має бути одне слово з максимальною частотою" 1 (length wordsWithSents)

testRealFile2 :: Test
testRealFile2 = TestCase $ do
    content <- readFile "test_multiple.txt"
    let (maxCount, wordsWithSents) = findMaxSentencesWithSameWords content
    assertEqual "test_multiple.txt: максимальна частота має бути 4" 4 maxCount
    assertEqual "test_multiple.txt: має бути 2 слова з максимальною частотою" 2 (length wordsWithSents)

allTests :: Test
allTests = TestList
    [ TestLabel "Нормалізація пробілів" testNormalizeSpaces
    , TestLabel "Розбиття на речення" testSplitIntoSentences
    , TestLabel "Виділення слів" testExtractWords
    , TestLabel "Приведення до нижнього регістру" testToLowerWord
    , TestLabel "Перевірка спільних слів" testHaveSameWords
    , TestLabel "Знаходження максимальної кількості речень" testFindMaxSentences
    , TestLabel "Реальний файл: test_single.txt" testRealFile1
    , TestLabel "Реальний файл: test_multiple.txt" testRealFile2
    ]

main :: IO ()
main = do
    putStrLn "Запуск тестів для Lab3..."
    putStrLn ""
    counts <- runTestTT allTests
    putStrLn ""
    if failures counts > 0 || errors counts > 0
        then do
            putStrLn "Деякі тести не пройшли!"
            exitFailure
        else do
            putStrLn "Всі тести пройшли успішно!"
            exitSuccess
