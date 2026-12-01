-- | Перетворення рядка у 'Text': стиснення пробілів, розбиття на слова,
--   розділові знаки та речення.
module Tokenizer
  ( squeezeSpaces
  , tokenize
  , splitSentences
  , parseText
  , parseWord
  ) where

import Prelude hiding (Word)
import Data.Char (isAlphaNum, isSpace)

import Grammar

-- | Табуляції, переведення рядка й послідовності пробілів -> один пробіл.
squeezeSpaces :: String -> String
squeezeSpaces = unwords . words

isWordChar :: Char -> Bool
isWordChar c = isAlphaNum c || c `elem` "'’ʼ`"

-- | Розбиває рядок на слова й розділові знаки. Дефіс усередині слова
--   ("будь-який", "Хіндлі-Мілнера") залишається частиною слова.
tokenize :: String -> [Token]
tokenize [] = []
tokenize s@(c : rest)
  | isSpace c    = tokenize rest
  | isWordChar c = let (w, rest') = spanWord s in TWord (Word (map Symbol w)) : tokenize rest'
  | otherwise    = TPunct (Punctuation c) : tokenize rest
  where
    spanWord str =
      let (a, b) = span isWordChar str
      in case b of
           ('-' : d : more) | isWordChar d ->
             let (a', b') = spanWord (d : more) in (a ++ "-" ++ a', b')
           _ -> (a, b)

-- | Кінець речення — один або кілька знаків . ! ? … поспіль
--   (разом із закривальними дужками/лапками після них).
splitSentences :: [Token] -> [Sentence]
splitSentences [] = []
splitSentences ts =
  let (body, rest) = break isEnd ts
      (ends, rest') = span (\t -> isEnd t || isCloser t) rest
      sentence = body ++ ends
  in if null (sentenceWords (Sentence sentence))
       then splitSentences rest'
       else Sentence sentence : splitSentences rest'
  where
    isEnd (TPunct (Punctuation p)) = p `elem` ".!?…"
    isEnd _ = False
    isCloser (TPunct (Punctuation p)) = p `elem` ")»\""
    isCloser _ = False

parseText :: String -> Text
parseText = Text . splitSentences . tokenize . squeezeSpaces

-- | Слово зі списку пошуку (без розділових знаків навколо).
parseWord :: String -> Maybe Word
parseWord s = case tokenize s of
  (TWord w : _) -> Just w
  _             -> Nothing
