import Data.List (sortBy)
import Data.Function (on)
import Data.Char (isSpace)
import System.IO (writeFile, readFile)

type Symbol   = Char
type Word     = String
type Sentence = String

normalizeWhitespace :: String -> String
normalizeWhitespace = unwords . words

countWords :: Sentence -> Int
countWords = length . words

trimLeading :: String -> String
trimLeading = dropWhile isSpace

splitSentences :: String -> [Sentence]
splitSentences [] = []
splitSentences text =
    let (sentence, rest) = break (`elem` ".!?") text
    in
        if null rest then
            let trimmed = trimLeading sentence
            in if null trimmed then [] else [trimmed]
        else
            let currentSentence = trimLeading (sentence ++ [head rest])
            in currentSentence : splitSentences (tail rest)

processText :: String -> [Sentence]
processText content =
  let
    normalizedText = normalizeWhitespace content
    
    sentences = splitSentences normalizedText
    
    sortedSentences = sortBy (compare `on` countWords) sentences
  in
    sortedSentences

main :: IO ()
main = do
  let inputFileName = "textbook.txt"
  let outputFileName = "sorted_sentences.txt"
  
  let sampleText = "I'm sorry. May? I have a headache; can you give me some advice? My brother is my best friend; we do everything together.   My favourite dessert is chocolate ice cream."
  writeFile inputFileName sampleText
  putStrLn $ "A demo file has been created '" ++ inputFileName ++ "'."

  putStrLn $ "Reading and processing the file..."
  content <- readFile inputFileName
  
  let sorted = processText content
  
  let outputLines = map (\s -> "(" ++ show (countWords s) ++ " words) " ++ s) sorted
  let outputContent = unlines outputLines
  
  putStrLn "\n--- SENTENCES SORTED BY NUMBER OF WORDS ---"
  putStrLn outputContent
  
  writeFile outputFileName outputContent
  putStrLn $ "The result is saved to a file '" ++ outputFileName ++ "'."