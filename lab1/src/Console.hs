{-# LANGUAGE OverloadedStrings #-}
-- | Введення з клавіатури. Кожна функція приймає старе значення:
--   якщо користувач натискає Enter, старе значення зберігається
--   (так одна й та сама форма працює і для додавання, і для коригування).
module Console
  ( say, ask
  , askText, askInt, askDouble, askDay, askMaybeDay
  , askChoice, pause, showT
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Data.Time (Day)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import System.IO (hFlush, stdout)
import Text.Read (readMaybe)

showT :: Show a => a -> Text
showT = T.pack . show

say :: Text -> IO ()
say = T.putStrLn

ask :: Text -> IO Text
ask prompt = do
  T.putStr (prompt <> ": ")
  hFlush stdout
  T.strip <$> T.getLine

-- | Загальна схема: показати підказку зі старим значенням, прочитати рядок,
--   розібрати; при помилці — повторити.
field :: Text -> (a -> Text) -> (Text -> Maybe a) -> Maybe a -> IO a
field label render parse old = do
  let hint = maybe "" (\v -> " [" <> render v <> "]") old
  s <- ask (label <> hint)
  case (T.null s, old) of
    (True, Just v) -> pure v
    _ -> case parse s of
      Just v  -> pure v
      Nothing -> say "  ! некоректне значення, спробуйте ще раз" >> field label render parse old

askText :: Text -> Maybe Text -> IO Text
askText l = field l id (\s -> if T.null s then Nothing else Just s)

askInt :: Text -> Maybe Int -> IO Int
askInt l = field l showT (readMaybe . T.unpack)

askDouble :: Text -> Maybe Double -> IO Double
askDouble l = field l showT (readMaybe . T.unpack . T.replace "," ".")

askDay :: Text -> Maybe Day -> IO Day
askDay l = field (l <> " (РРРР-ММ-ДД)") showT (iso8601ParseM . T.unpack)

-- | Дата, яку можна не вказувати: "-" означає "немає".
askMaybeDay :: Text -> Maybe (Maybe Day) -> IO (Maybe Day)
askMaybeDay l = field (l <> " (РРРР-ММ-ДД або -)") (maybe "-" showT) parse
  where
    parse "-" = Just Nothing
    parse s   = Just <$> iso8601ParseM (T.unpack s)

-- | Меню: показує пункти і повертає номер вибраного.
askChoice :: Text -> [Text] -> IO Int
askChoice title items = do
  say ""
  say ("== " <> title <> " ==")
  mapM_ (\(i, t) -> say ("  " <> showT i <> ". " <> t)) (zip [1 :: Int ..] items)
  say "  0. Назад / вихід"
  n <- askInt "Ваш вибір" Nothing
  if n >= 0 && n <= length items then pure n else askChoice title items

pause :: IO ()
pause = () <$ ask "Enter — продовжити"
