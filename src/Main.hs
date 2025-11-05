module Main where

import TextTypes
import TextProcessor
import System.IO
import System.Environment (getArgs)
import Control.Exception (catch, IOException)
import Data.List (nub)

readTextFile :: FilePath -> IO (Maybe String)
readTextFile path = 
    (Just <$> readFile path) `catch` handler
  where
    handler :: IOException -> IO (Maybe String)
    handler e = do
        putStrLn $ "Помилка читання файлу: " ++ show e
        return Nothing

main :: IO ()
main = do
    args <- getArgs
    
    case args of
        [] -> do
            putStrLn "Помилка: Не вказано файл для аналізу!"
            putStrLn ""
            putStrLn "Використання:"
            putStrLn "  cabal run lab3 <файл>"
            putStrLn ""
            putStrLn "Приклад:"
            putStrLn "  cabal run lab3 textbook.txt"
        (filePath:_) -> do
            putStrLn "=== Програма обробки тексту підручника ==="
            putStrLn ""
            
            maybeContent <- readTextFile filePath
            processFile maybeContent

processFile :: Maybe String -> IO ()
processFile Nothing = putStrLn "Не вдалося прочитати файл."
processFile (Just content) = do
    putStrLn $ "Файл успішно прочитано (" ++ show (length content) ++ " символів)"
    putStrLn ""
    
    let normalized = normalizeSpaces content
    putStrLn "Текст нормалізовано (табуляції та послідовності пробілів замінено одним пробілом)"
    putStrLn ""
    
    let sentences = splitIntoSentences normalized
    putStrLn $ "Знайдено речень: " ++ show (length sentences)
    putStrLn ""
    
    let result = findMaxSentencesWithSameWords normalized
    
    putStrLn "=== РЕЗУЛЬТАТ ==="
    putStrLn $ formatResult result
