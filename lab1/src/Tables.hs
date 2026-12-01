{-# LANGUAGE OverloadedStrings #-}
-- | Типи-записи для 8 таблиць БД і їхні instances класів
--   'Record', 'Pretty', 'Form' та 'QueryResults'.
module Tables where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import Database.MySQL.Simple.Param (render)
import Database.MySQL.Simple.QueryResults (QueryResults (..))

import Console
import Record

-- | 0 = ще не збережений у БД
newId :: Int
newId = 0

-- ===================================================================== види ПЗ
data Kind = Kind
  { kId :: Int, kName :: Text, kDescription :: Text }

instance QueryResults Kind where
  convertResults = runRow (Kind <$> col <*> col <*> col) 3

instance Record Kind where
  tableName _ = "software_kinds"
  columns _   = ["name", "description"]
  recordId    = kId
  setId i x   = x { kId = i }
  values x    = [render (kName x), render (kDescription x)]

instance Pretty Kind where
  title _  = "Види ПЗ"
  pretty x = showT (kId x) <> ". " <> kName x <> " — " <> kDescription x

instance Form Kind where
  form old = Kind (maybe newId kId old)
    <$> askText "Назва виду" (kName <$> old)
    <*> askText "Опис" (kDescription <$> old)

-- ================================================================== розробники
data Developer = Developer
  { dId :: Int, dName :: Text, dOrg :: Text, dEmail :: Text }

instance QueryResults Developer where
  convertResults = runRow (Developer <$> col <*> col <*> col <*> col) 4

instance Record Developer where
  tableName _ = "developers"
  columns _   = ["full_name", "organization", "email"]
  recordId    = dId
  setId i x   = x { dId = i }
  values x    = [render (dName x), render (dOrg x), render (dEmail x)]

instance Pretty Developer where
  title _  = "Автори / розробники"
  pretty x = showT (dId x) <> ". " <> dName x <> " (" <> dOrg x <> ") <" <> dEmail x <> ">"

instance Form Developer where
  form old = Developer (maybe newId dId old)
    <$> askText "ПІБ / назва" (dName <$> old)
    <*> askText "Організація" (dOrg <$> old)
    <*> askText "E-mail" (dEmail <$> old)

-- ============================================================ програмні засоби
data Software = Software
  { sId :: Int
  , sTitle :: Text
  , sAnnotation :: Text
  , sKindId :: Int
  , sVersion :: Text
  , sLicense :: Text
  , sFrom :: Day
  , sUntil :: Maybe Day
  }

instance QueryResults Software where
  convertResults = runRow
    (Software <$> col <*> col <*> col <*> col <*> col <*> col <*> col <*> col) 8

instance Record Software where
  tableName _ = "software"
  columns _   = ["title", "annotation", "kind_id", "version", "license", "valid_from", "valid_until"]
  recordId    = sId
  setId i x   = x { sId = i }
  values x    = [ render (sTitle x), render (sAnnotation x), render (sKindId x)
                , render (sVersion x), render (sLicense x), render (sFrom x), render (sUntil x) ]

instance Pretty Software where
  title _  = "Програмні засоби"
  pretty x = showT (sId x) <> ". " <> sTitle x <> " " <> sVersion x
    <> "  [вид " <> showT (sKindId x) <> "; діє " <> showT (sFrom x) <> " — "
    <> maybe "безстроково" showT (sUntil x) <> "]\n      " <> sAnnotation x
    <> "\n      умови: " <> sLicense x

instance Form Software where
  form old = Software (maybe newId sId old)
    <$> askText "Назва" (sTitle <$> old)
    <*> askText "Анотація" (sAnnotation <$> old)
    <*> askInt "id виду" (sKindId <$> old)
    <*> askText "Версія" (sVersion <$> old)
    <*> askText "Умови використання" (sLicense <$> old)
    <*> askDay "Діє з" (sFrom <$> old)
    <*> askMaybeDay "Діє до" (sUntil <$> old)

-- ================================================================ ПЗ — автори
data Authorship = Authorship
  { aId :: Int, aSoftwareId :: Int, aDeveloperId :: Int, aRole :: Text }

instance QueryResults Authorship where
  convertResults = runRow (Authorship <$> col <*> col <*> col <*> col) 4

instance Record Authorship where
  tableName _ = "software_developers"
  columns _   = ["software_id", "developer_id", "role"]
  recordId    = aId
  setId i x   = x { aId = i }
  values x    = [render (aSoftwareId x), render (aDeveloperId x), render (aRole x)]

instance Pretty Authorship where
  title _  = "Авторство (ПЗ — розробник)"
  pretty x = showT (aId x) <> ". ПЗ " <> showT (aSoftwareId x)
    <> " ← розробник " <> showT (aDeveloperId x) <> " (" <> aRole x <> ")"

instance Form Authorship where
  form old = Authorship (maybe newId aId old)
    <$> askInt "id ПЗ" (aSoftwareId <$> old)
    <*> askInt "id розробника" (aDeveloperId <$> old)
    <*> askText "Роль" (aRole <$> old)

-- ================================================================ дистрибутиви
data Distribution = Distribution
  { dsId :: Int, dsSoftwareId :: Int, dsServer :: Text, dsPath :: Text, dsSize :: Double }

instance QueryResults Distribution where
  convertResults = runRow (Distribution <$> col <*> col <*> col <*> col <*> col) 5

instance Record Distribution where
  tableName _ = "distributions"
  columns _   = ["software_id", "server", "path", "size_mb"]
  recordId    = dsId
  setId i x   = x { dsId = i }
  values x    = [render (dsSoftwareId x), render (dsServer x), render (dsPath x), render (dsSize x)]

instance Pretty Distribution where
  title _  = "Дистрибутиви"
  pretty x = showT (dsId x) <> ". ПЗ " <> showT (dsSoftwareId x) <> ": "
    <> dsServer x <> " " <> dsPath x <> " (" <> showT (dsSize x) <> " МБ)"

instance Form Distribution where
  form old = Distribution (maybe newId dsId old)
    <$> askInt "id ПЗ" (dsSoftwareId <$> old)
    <*> askText "Сервер" (dsServer <$> old)
    <*> askText "Шлях" (dsPath <$> old)
    <*> askDouble "Розмір, МБ" (dsSize <$> old)

-- ================================================================ користувачі
data NetUser = NetUser
  { uId :: Int, uName :: Text, uGroup :: Text, uLogin :: Text, uRegistered :: Day }

instance QueryResults NetUser where
  convertResults = runRow (NetUser <$> col <*> col <*> col <*> col <*> col) 5

instance Record NetUser where
  tableName _ = "net_users"
  columns _   = ["full_name", "user_group", "login", "registered"]
  recordId    = uId
  setId i x   = x { uId = i }
  values x    = [render (uName x), render (uGroup x), render (uLogin x), render (uRegistered x)]

instance Pretty NetUser where
  title _  = "Користувачі мережі"
  pretty x = showT (uId x) <> ". " <> uName x <> ", " <> uGroup x
    <> " (логін " <> uLogin x <> ", з " <> showT (uRegistered x) <> ")"

instance Form NetUser where
  form old = NetUser (maybe newId uId old)
    <$> askText "ПІБ" (uName <$> old)
    <*> askText "Група / кафедра" (uGroup <$> old)
    <*> askText "Логін" (uLogin <$> old)
    <*> askDay "Дата реєстрації" (uRegistered <$> old)

-- ==================================================================== оцінки
data Rating = Rating
  { rId :: Int, rSoftwareId :: Int, rUserId :: Int, rScore :: Int, rComment :: Text }

instance QueryResults Rating where
  convertResults = runRow (Rating <$> col <*> col <*> col <*> col <*> col) 5

instance Record Rating where
  tableName _ = "ratings"
  columns _   = ["software_id", "user_id", "score", "comment"]
  recordId    = rId
  setId i x   = x { rId = i }
  values x    = [render (rSoftwareId x), render (rUserId x), render (rScore x), render (rComment x)]

instance Pretty Rating where
  title _  = "Оцінки користувачів"
  pretty x = showT (rId x) <> ". ПЗ " <> showT (rSoftwareId x) <> ", користувач "
    <> showT (rUserId x) <> ": " <> T.replicate (rScore x) "*"
    <> (if T.null (rComment x) then "" else " — " <> rComment x)

instance Form Rating where
  form old = Rating (maybe newId rId old)
    <$> askInt "id ПЗ" (rSoftwareId <$> old)
    <*> askInt "id користувача" (rUserId <$> old)
    <*> score
    <*> (noDash <$> askText "Коментар (- якщо немає)" (rComment <$> old))
    where
      noDash c = if c == "-" then "" else c
      score = do
        n <- askInt "Оцінка 1..5" (rScore <$> old)
        if n >= 1 && n <= 5 then pure n else say "  ! від 1 до 5" >> score

-- ============================================================ журнал запусків
data Usage = Usage
  { lId :: Int, lSoftwareId :: Int, lUserId :: Int, lDate :: Day, lMinutes :: Int }

instance QueryResults Usage where
  convertResults = runRow (Usage <$> col <*> col <*> col <*> col <*> col) 5

instance Record Usage where
  tableName _ = "usage_log"
  columns _   = ["software_id", "user_id", "used_on", "minutes"]
  recordId    = lId
  setId i x   = x { lId = i }
  values x    = [render (lSoftwareId x), render (lUserId x), render (lDate x), render (lMinutes x)]

instance Pretty Usage where
  title _  = "Журнал використання"
  pretty x = showT (lId x) <> ". " <> showT (lDate x) <> ": ПЗ " <> showT (lSoftwareId x)
    <> ", користувач " <> showT (lUserId x) <> ", " <> showT (lMinutes x) <> " хв"

instance Form Usage where
  form old = Usage (maybe newId lId old)
    <$> askInt "id ПЗ" (lSoftwareId <$> old)
    <*> askInt "id користувача" (lUserId <$> old)
    <*> askDay "Дата" (lDate <$> old)
    <*> askInt "Хвилин" (lMinutes <$> old)
