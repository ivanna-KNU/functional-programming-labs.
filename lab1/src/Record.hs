{-# LANGUAGE ScopedTypeVariables #-}
-- | Класи типів, через які програма працює з будь-якою таблицею однаково.
module Record
  ( Record (..)
  , Pretty (..)
  , Form (..)
  , Row, col, runRow
  ) where

import Data.ByteString (ByteString)
import Data.Proxy (Proxy)
import Data.Text (Text)
import Database.MySQL.Base.Types (Field)
import Database.MySQL.Simple.Param (Action)
import Database.MySQL.Simple.QueryResults (QueryResults, convertError)
import Database.MySQL.Simple.Result (Result, convert)

-- | Запис, що зберігається в таблиці MySQL.
--   Перший стовпець таблиці завжди @id@, решта перелічені у 'columns'.
class QueryResults a => Record a where
  tableName :: Proxy a -> String
  columns   :: Proxy a -> [String]
  recordId  :: a -> Int
  setId     :: Int -> a -> a
  -- | значення стовпців 'columns' у тому ж порядку
  values    :: a -> [Action]

-- | Як показати запис користувачу.
class Pretty a where
  title  :: Proxy a -> Text     -- назва таблиці для меню
  pretty :: a -> Text           -- один рядок списку

-- | Як ввести запис з клавіатури. 'Nothing' — новий запис,
--   'Just x' — коригування x (Enter залишає старе значення).
class Form a where
  form :: Maybe a -> IO a

-- ---------------------------------------------------------------------------
-- Маленький аплікативний розбірник рядка результату. Дозволяє писати
--   instance QueryResults T where convertResults = runRow (T <$> col <*> col ...)
-- ---------------------------------------------------------------------------

newtype Row a = Row ([(Field, Maybe ByteString)] -> Maybe (a, [(Field, Maybe ByteString)]))

instance Functor Row where
  fmap f (Row p) = Row $ \s -> fmap (\(a, r) -> (f a, r)) (p s)

instance Applicative Row where
  pure x = Row $ \s -> Just (x, s)
  Row pf <*> Row pa = Row $ \s -> case pf s of
    Nothing      -> Nothing
    Just (f, s') -> fmap (\(a, r) -> (f a, r)) (pa s')

col :: Result a => Row a
col = Row $ \s -> case s of
  ((f, v) : rest) -> Just (convert f v, rest)
  []              -> Nothing

runRow :: Row a -> Int -> [Field] -> [Maybe ByteString] -> a
runRow (Row p) n fs vs = case p (zip fs vs) of
  Just (x, []) -> x
  _            -> convertError fs vs n
