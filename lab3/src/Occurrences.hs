-- | Варіант 10: для кожного слова зі списку — скільки разів воно зустрічається
--   в кожному реченні; слова сортуються за спаданням загальної кількості входжень.
module Occurrences
  ( WordStat (..)
  , countIn
  , wordStats
  ) where

import Prelude hiding (Word)
import Data.List (nub, sortBy)
import qualified Data.Map.Strict as M
import Data.Ord (comparing, Down (..))

import Grammar

data WordStat = WordStat
  { wsWord     :: String   -- слово (у нижньому регістрі)
  , wsPerSent  :: [Int]    -- кількість у реченні 1, 2, 3, ...
  , wsTotal    :: Int
  }

-- | Скільки разів кожне слово речення зустрічається в ньому (без регістру).
countIn :: Sentence -> M.Map String Int
countIn s = M.fromListWith (+) [(normalized w, 1) | w <- sentenceWords s]

-- | Статистика для списку слів; повтори у списку відкидаються.
--   Порядок: за спаданням загальної кількості, при рівності — за абеткою.
wordStats :: Text -> [Word] -> [WordStat]
wordStats (Text sentences) ws = sortBy order (map stat keys)
  where
    keys   = nub (map normalized ws)
    tables = map countIn sentences          -- рахуємо кожне речення один раз
    stat k = let per = map (M.findWithDefault 0 k) tables
             in WordStat k per (sum per)
    order  = comparing (Down . wsTotal) <> comparing (alphabetKey . wsWord)
