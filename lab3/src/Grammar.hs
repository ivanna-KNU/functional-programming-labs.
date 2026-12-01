-- | Типи для подання тексту: Символ, Слово, Розділовий знак, Речення, Текст.
module Grammar
  ( Symbol (..)
  , Word (..)
  , Punctuation (..)
  , Token (..)
  , Sentence (..)
  , Text (..)
  , wordString
  , normalized
  , sentenceWords
  , render
  , alphabetKey
  ) where

import Prelude hiding (Word)
import Data.Char (ord, toLower)
import Data.List (elemIndex)

-- | Символ — літера, цифра, апостроф або дефіс усередині слова.
newtype Symbol = Symbol Char
  deriving (Eq, Show)

-- | Слово — послідовність символів.
newtype Word = Word [Symbol]
  deriving (Eq, Show)

-- | Розділовий знак: . , ; : ! ? ( ) " … та інші.
newtype Punctuation = Punctuation Char
  deriving (Eq, Show)

-- | Елемент речення.
data Token = TWord Word | TPunct Punctuation
  deriving (Eq, Show)

-- | Речення — послідовність слів і розділових знаків.
newtype Sentence = Sentence [Token]
  deriving (Eq, Show)

-- | Текст — послідовність речень.
newtype Text = Text [Sentence]
  deriving (Eq, Show)

wordString :: Word -> String
wordString (Word cs) = [c | Symbol c <- cs]

-- | Слово в нижньому регістрі, різні апострофи зведені до одного.
normalized :: Word -> String
normalized = map (unifyApostrophe . toLower) . wordString
  where
    unifyApostrophe c | c `elem` "’ʼ`" = '\''
                      | otherwise      = c

sentenceWords :: Sentence -> [Word]
sentenceWords (Sentence ts) = [w | TWord w <- ts]

-- | Речення назад у рядок: слова через один пробіл; більшість знаків
--   пишеться впритул до попереднього слова, тире й стрілка — з пробілами,
--   після відкривальної дужки чи лапки пробілу немає.
render :: Sentence -> String
render (Sentence ts) = go True ts
  where
    go _ [] = ""
    go glued (TWord w : rest) = (if glued then "" else " ") ++ wordString w ++ go False rest
    go glued (TPunct (Punctuation c) : rest)
      | c `elem` "([«{" = (if glued then "" else " ") ++ [c] ++ go True rest
      | c `elem` "—–→"  = (if glued then "" else " ") ++ [c] ++ go False rest
      | otherwise       = c : go False rest

-- | Ключ для сортування за українською абеткою (стандартне порівняння Char
--   ставить і, ї, є, ґ після я, бо в Unicode вони стоять окремо).
alphabetKey :: String -> [Int]
alphabetKey = map key
  where
    alphabet = "абвгґдеєжзиіїйклмнопрстуфхцчшщьюя"
    key c = case elemIndex (toLower c) alphabet of
      Just i  -> 1000 + i          -- кирилиця після латиниці й цифр
      Nothing -> ord (toLower c)
