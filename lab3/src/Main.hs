-- | Лабораторна №3, варіант 10.
--   Є текст і список слів. Для кожного слова зі списку знайти, скільки разів
--   воно зустрічається в кожному реченні, і розсортувати слова за спаданням
--   загальної кількості входжень.
--
--   lab3 <файл з текстом> [файл зі словами]
--   (якщо файлу зі словами немає — слова вводяться з клавіатури в один рядок)
module Main (main) where

import Prelude hiding (Word)
import Control.Monad (forM_, when)
import Data.List (intercalate)
import Data.Maybe (mapMaybe)
import System.Environment (getArgs)
import System.IO
import Text.Printf (printf)

import Grammar
import Occurrences
import Tokenizer

main :: IO ()
main = do
  mapM_ (`hSetEncoding` utf8) [stdin, stdout]
  hSetBuffering stdout NoBuffering
  args <- getArgs
  (textFile, wordsSrc) <- case args of
    [t, w] -> pure (t, Just w)
    [t]    -> pure (t, Nothing)
    _      -> pure ("lab3/data/textbook.txt", Just "lab3/data/words.txt")

  raw <- readUtf8 textFile
  let Text sentences = parseText raw
  wordsLine <- case wordsSrc of
    Just f  -> readUtf8 f
    Nothing -> putStr "Слова через пробіл або кому: " >> getLine
  let query = mapMaybe parseWord (words (map (\c -> if c == ',' then ' ' else c) wordsLine))

  printf "Текст: %s — речень: %d\n\n" textFile (length sentences)
  forM_ (zip [1 :: Int ..] sentences) $ \(i, s) -> printf "%3d. %s\n" i (render s)

  let stats = wordStats (Text sentences) query
  putStrLn ""
  putStrLn ("Слова: " ++ intercalate ", " (map wordString query))
  putStrLn "\nРезультат (за спаданням загальної кількості входжень):\n"
  forM_ stats $ \st -> do
    let hits = [ show i ++ (if c > 1 then "(×" ++ show c ++ ")" else "")
               | (i, c) <- zip [1 :: Int ..] (wsPerSent st), c > 0 ]
    printf "%-14s %3d   %s\n" (wsWord st) (wsTotal st)
      (if null hits then "— не зустрічається" else "речення: " ++ unwords hits)

  -- повна таблиця "слово × речення"
  let n = length sentences
  when (n <= 40) $ do
    putStrLn "\nТаблиця входжень (рядок — слово, стовпець — номер речення):\n"
    printf "%-14s" ""
    forM_ [1 .. n] (printf "%3d")
    printf "%7s\n" "всього"
    forM_ stats $ \st -> do
      printf "%-14s" (wsWord st)
      forM_ (wsPerSent st) $ \c -> printf "%3s" (if c == 0 then "." else show c)
      printf "%7d\n" (wsTotal st)

readUtf8 :: FilePath -> IO String
readUtf8 f = do
  h <- openFile f ReadMode
  hSetEncoding h utf8
  hGetContents' h
