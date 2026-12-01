{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Доступ до MySQL: CRUD для будь-якого 'Record' і пошукові запити.
module Store
  ( open
  , selectAll, selectOne, insert, update, remove
  , searchByWord, byKind, byDeveloper, expiringBefore, whereIsDistribution
  , Popularity (..), popularity
  , GroupUsage (..), usageByGroup
  ) where

import Data.List (intercalate)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Proxy (Proxy (..))
import Data.String (fromString)
import Data.Text (Text)
import Data.Time (Day)
import Database.MySQL.Base.Types (Option (CharsetName))
import Database.MySQL.Simple
import Database.MySQL.Simple.Param (render)
import Database.MySQL.Simple.QueryResults (QueryResults (..))
import System.Environment (lookupEnv)

import Record
import Tables

-- | Параметри з оточення: MYSQL_HOST, MYSQL_PORT, MYSQL_USER, MYSQL_PASSWORD, MYSQL_DB.
open :: IO Connection
open = do
  host <- env "MYSQL_HOST" "127.0.0.1"
  port <- env "MYSQL_PORT" "3306"
  usr  <- env "MYSQL_USER" "root"
  pwd  <- env "MYSQL_PASSWORD" ""
  db   <- env "MYSQL_DB" "faculty_software"
  connect defaultConnectInfo
    { connectHost = host, connectPort = read port, connectUser = usr
    , connectPassword = pwd, connectDatabase = db
    , connectOptions = [CharsetName "utf8mb4"] }
  where env k d = fromMaybe d <$> lookupEnv k

-- ------------------------------------------------------------------ CRUD

selectSql :: Record a => Proxy a -> String
selectSql p = "SELECT " ++ intercalate ", " ("id" : columns p) ++ " FROM " ++ tableName p

selectAll :: forall a. Record a => Connection -> IO [a]
selectAll c = query_ c (fromString (selectSql (Proxy :: Proxy a) ++ " ORDER BY id"))

selectOne :: forall a. Record a => Connection -> Int -> IO (Maybe a)
selectOne c i = listToMaybe <$>
  query c (fromString (selectSql (Proxy :: Proxy a) ++ " WHERE id = ?")) (Only i)

insert :: forall a. Record a => Connection -> a -> IO a
insert c x = do
  let p = Proxy :: Proxy a
      q = "INSERT INTO " ++ tableName p ++ " (" ++ intercalate ", " (columns p)
          ++ ") VALUES (" ++ intercalate ", " ("?" <$ columns p) ++ ")"
  _ <- execute c (fromString q) (values x)
  i <- insertID c
  pure (setId (fromIntegral i) x)

update :: forall a. Record a => Connection -> a -> IO ()
update c x = do
  let p = Proxy :: Proxy a
      q = "UPDATE " ++ tableName p ++ " SET "
          ++ intercalate ", " [k ++ " = ?" | k <- columns p] ++ " WHERE id = ?"
  _ <- execute c (fromString q) (values x ++ [render (recordId x)])
  pure ()

remove :: Record a => Connection -> Proxy a -> Int -> IO Bool
remove c p i = (> 0) <$>
  execute c (fromString ("DELETE FROM " ++ tableName p ++ " WHERE id = ?")) (Only i)

-- ------------------------------------------------------------------ пошук

softwareCols :: Query
softwareCols = "SELECT s.id, s.title, s.annotation, s.kind_id, s.version, s.license, \
               \s.valid_from, s.valid_until FROM software s "

-- | Пошук за словом у назві або анотації.
searchByWord :: Connection -> Text -> IO [Software]
searchByWord c w = query c (softwareCols <> "WHERE s.title LIKE ? OR s.annotation LIKE ? ORDER BY s.title")
  (pat, pat)
  where pat = "%" <> w <> "%"

-- | ПЗ заданого виду (за частиною назви виду).
byKind :: Connection -> Text -> IO [Software]
byKind c k = query c (softwareCols <> "JOIN software_kinds k ON k.id = s.kind_id \
                      \WHERE k.name LIKE ? ORDER BY s.title") (Only ("%" <> k <> "%"))

-- | ПЗ, у створенні якого брав участь розробник (за частиною ПІБ).
byDeveloper :: Connection -> Text -> IO [Software]
byDeveloper c d = query c (softwareCols <> "JOIN software_developers sd ON sd.software_id = s.id \
                           \JOIN developers d ON d.id = sd.developer_id \
                           \WHERE d.full_name LIKE ? ORDER BY s.title") (Only ("%" <> d <> "%"))

-- | Ліцензії, термін яких закінчується до заданої дати.
expiringBefore :: Connection -> Day -> IO [Software]
expiringBefore c day = query c (softwareCols <> "WHERE s.valid_until IS NOT NULL \
                                \AND s.valid_until <= ? ORDER BY s.valid_until") (Only day)

-- | Де лежить дистрибутив ПЗ (за частиною назви).
whereIsDistribution :: Connection -> Text -> IO [(Text, Text, Text, Double)]
whereIsDistribution c t = query c
  "SELECT s.title, d.server, d.path, d.size_mb FROM distributions d \
  \JOIN software s ON s.id = d.software_id WHERE s.title LIKE ? ORDER BY s.title"
  (Only ("%" <> t <> "%"))

-- ------------------------------------------------------------------ статистика

-- | Популярність: середня оцінка, кількість оцінок, користувачів, запусків, хвилин.
data Popularity = Popularity
  { pTitle :: Text, pAvg :: Maybe Double, pVotes :: Int
  , pUsers :: Int, pRuns :: Int, pMinutes :: Int }

instance QueryResults Popularity where
  convertResults = runRow (Popularity <$> col <*> col <*> col <*> col <*> col <*> col) 6

popularity :: Connection -> IO [Popularity]
popularity c = query_ c
  "SELECT s.title, \
  \  (SELECT AVG(score) FROM ratings r WHERE r.software_id = s.id), \
  \  (SELECT COUNT(*)   FROM ratings r WHERE r.software_id = s.id), \
  \  (SELECT COUNT(DISTINCT user_id) FROM usage_log u WHERE u.software_id = s.id), \
  \  (SELECT COUNT(*)   FROM usage_log u WHERE u.software_id = s.id), \
  \  (SELECT CAST(COALESCE(SUM(minutes), 0) AS SIGNED) FROM usage_log u WHERE u.software_id = s.id) \
  \FROM software s ORDER BY 6 DESC, 2 DESC"

-- | Скільки хвилин кожна група/кафедра провела в кожному ПЗ.
data GroupUsage = GroupUsage { gGroup :: Text, gTitle :: Text, gMinutes :: Int }

instance QueryResults GroupUsage where
  convertResults = runRow (GroupUsage <$> col <*> col <*> col) 3

usageByGroup :: Connection -> IO [GroupUsage]
usageByGroup c = query_ c
  "SELECT n.user_group, s.title, CAST(SUM(u.minutes) AS SIGNED) FROM usage_log u \
  \JOIN net_users n ON n.id = u.user_id JOIN software s ON s.id = u.software_id \
  \GROUP BY n.user_group, s.title ORDER BY n.user_group, 3 DESC"
