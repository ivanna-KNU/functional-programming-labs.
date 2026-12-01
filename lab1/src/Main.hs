{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | ІС "Програмне забезпечення на мережі факультету" — консольне меню.
module Main (main) where

import Control.Exception (try)
import Database.MySQL.Base (MySQLError (..))
import Control.Monad (forM_, unless)
import Data.Proxy (Proxy (..))
import qualified Data.Text as T
import Database.MySQL.Simple (Connection, close)
import Data.Time (getCurrentTime, utctDay, addDays)
import Text.Printf (printf)
import System.IO

import Console
import Record
import Store
import Tables

-- | Таблиця, з якою можна працювати через загальне меню.
--   Тип запису схований всередині, тому всі таблиці лежать в одному списку.
data Table = forall a. (Record a, Pretty a, Form a) => Table (Proxy a)

tables :: [Table]
tables =
  [ Table (Proxy :: Proxy Software)
  , Table (Proxy :: Proxy Kind)
  , Table (Proxy :: Proxy Developer)
  , Table (Proxy :: Proxy Authorship)
  , Table (Proxy :: Proxy Distribution)
  , Table (Proxy :: Proxy NetUser)
  , Table (Proxy :: Proxy Rating)
  , Table (Proxy :: Proxy Usage)
  ]

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stdin utf8
  hSetBuffering stdout NoBuffering
  conn <- open
  say "ІС «Програмне забезпечення на мережі факультету»"
  mainMenu conn
  close conn

mainMenu :: Connection -> IO ()
mainMenu c = do
  n <- askChoice "Головне меню"
         ["Таблиці (перегляд, введення, коригування)", "Пошук", "Статистика та популярність"]
  case n of
    0 -> say "До побачення!"
    1 -> tablesMenu c >> mainMenu c
    2 -> searchMenu c >> mainMenu c
    3 -> statsMenu c >> mainMenu c
    _ -> mainMenu c

tablesMenu :: Connection -> IO ()
tablesMenu c = do
  n <- askChoice "Таблиці" [title p | Table p <- tables]
  unless (n == 0) $ do
    case tables !! (n - 1) of Table p -> tableMenu c p
    tablesMenu c

-- | Одне меню на всі таблиці: працює для будь-якого типу з instances
--   Record / Pretty / Form.
tableMenu :: forall a. (Record a, Pretty a, Form a) => Connection -> Proxy a -> IO ()
tableMenu c p = do
  n <- askChoice (title p) ["Показати всі", "Додати", "Змінити", "Видалити"]
  case n of
    0 -> pure ()
    1 -> do
      xs <- selectAll c :: IO [a]
      mapM_ (say . pretty) xs
      say ("Записів: " <> showT (length xs))
      pause >> again
    2 -> do
      x <- form Nothing :: IO a
      r <- safely (insert c x)
      forM_ r $ \x' -> say ("Додано: " <> pretty x')
      again
    3 -> do
      i <- askInt "id запису" Nothing
      mx <- selectOne c i :: IO (Maybe a)
      case mx of
        Nothing -> say "Запис не знайдено"
        Just x  -> do
          say (pretty x)
          say "(Enter — залишити старе значення)"
          x' <- form (Just x)
          r <- safely (update c x')
          forM_ r $ \_ -> say "Збережено"
      again
    4 -> do
      i <- askInt "id запису" Nothing
      r <- safely (remove c p i)
      forM_ r $ \ok -> say (if ok then "Видалено" else "Запис не знайдено")
      again
    _ -> again
  where again = tableMenu c p

-- | Помилки MySQL (наприклад, неіснуючий зовнішній ключ) не мають
--   завершувати програму — показуємо їх і повертаємось у меню.
safely :: IO b -> IO (Maybe b)
safely act = do
  r <- try act
  case r of
    Left (e :: MySQLError) -> say ("Помилка БД: " <> T.pack (errMessage e)) >> pure Nothing
    Right v -> pure (Just v)

searchMenu :: Connection -> IO ()
searchMenu c = do
  n <- askChoice "Пошук"
         [ "За словом у назві чи анотації", "За видом ПЗ", "За автором / розробником"
         , "Ліцензії, що закінчились або закінчуються протягом N днів", "Де записаний дистрибутив" ]
  case n of
    0 -> pure ()
    1 -> ask "Слово" >>= searchByWord c >>= list >> searchMenu c
    2 -> ask "Вид (частина назви)" >>= byKind c >>= list >> searchMenu c
    3 -> ask "Автор (частина імені)" >>= byDeveloper c >>= list >> searchMenu c
    4 -> do
      d <- askInt "Скільки днів" (Just 365)
      today <- utctDay <$> getCurrentTime
      expiringBefore c (addDays (fromIntegral d) today) >>= list
      searchMenu c
    5 -> do
      rows <- ask "Назва ПЗ" >>= whereIsDistribution c
      forM_ rows $ \(t, srv, path, mb) ->
        say (t <> ": " <> srv <> "  " <> path <> "  (" <> showT mb <> " МБ)")
      found (length rows)
      searchMenu c
    _ -> searchMenu c
  where
    list xs = mapM_ (say . pretty) xs >> found (length xs)
    found k = say ("Знайдено: " <> showT k) >> pause

statsMenu :: Connection -> IO ()
statsMenu c = do
  n <- askChoice "Статистика" ["Популярність програмних засобів", "Використання по групах / кафедрах"]
  case n of
    0 -> pure ()
    1 -> do
      rows <- popularity c
      printf "%-26s %7s %7s %9s %8s %8s\n"
        ("Програмний засіб" :: String) ("оцінка" :: String) ("голосів" :: String)
        ("користув." :: String) ("запусків" :: String) ("хвилин" :: String)
      forM_ rows $ \r ->
        printf "%-26s %7s %7d %9d %8d %8d\n" (T.unpack (T.take 26 (pTitle r)))
          (maybe "-" (printf "%.2f") (pAvg r) :: String)
          (pVotes r) (pUsers r) (pRuns r) (pMinutes r)
      pause >> statsMenu c
    2 -> do
      rows <- usageByGroup c
      forM_ rows $ \g -> printf "%-12s %-26s %5d хв\n"
        (T.unpack (gGroup g)) (T.unpack (gTitle g)) (gMinutes g)
      pause >> statsMenu c
    _ -> statsMenu c
