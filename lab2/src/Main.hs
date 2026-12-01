-- | Лабораторна №2, варіант 2: паралельний пошук мінімального шляху
--   у зваженому графі на n потоках.
--
--   lab2 <файл>               — граф з файлу, вершини й кількість потоків з клавіатури
--   lab2 bench [n] [m] [seed] — заміри часу на випадковому графі для 1, 2, 4, ... потоків
module Main (main) where

import Control.Concurrent (setNumCapabilities)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.IORef
import Data.Array.Unboxed
import Data.List (elemIndex, intercalate)
import GHC.Clock (getMonotonicTime)
import GHC.Conc (getNumProcessors)
import System.Environment (getArgs)
import System.IO
import Text.Printf (printf)
import Text.Read (readMaybe)

import Graph
import ShortestPath

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stdin utf8
  hSetBuffering stdout NoBuffering
  args <- getArgs
  case args of
    ("bench" : rest) -> bench (map read rest)
    [file]           -> interactive file
    _                -> interactive "lab2/data/roads.txt"

-- ---------------------------------------------------------------- діалог

interactive :: FilePath -> IO ()
interactive file = do
  (g, names) <- readNamedGraph file
  printf "Граф з файлу %s: %d вершин, %d ребер\n" file (vertices g) (snd (bounds (from g)) + 1)
  putStrLn ("Вершини: " ++ intercalate ", " names)
  s <- askVertex names "Звідки"
  t <- askVertex names "Куди"
  cores <- getNumProcessors
  k <- askInt ("Кількість потоків (ядер у системі: " ++ show cores ++ ")")
  setNumCapabilities k
  (res, sec) <- timed (parallelBellmanFord k g s)
  let d = dist res ! t
  if d >= infinity
    then putStrLn "Шляху немає"
    else do
      printf "Мінімальна довжина: %d\n" d
      putStrLn ("Шлях: " ++ intercalate " -> " (map (names !!) (pathTo res t)))
  printf "Потоків: %d, раундів: %d, час: %.6f с\n" k (rounds res) sec
  -- перевірка послідовним Дейкстрою
  let ok = dijkstra g s == dist res
  putStrLn ("Перевірка Дейкстрою: " ++ if ok then "збігається" else "НЕ збігається")

askVertex :: [String] -> String -> IO Int
askVertex names label = do
  putStr (label ++ ": ") >> hFlush stdout
  l <- getLine
  case elemIndex (trim l) names of
    Just i  -> pure i
    Nothing -> putStrLn "  немає такої вершини" >> askVertex names label
  where trim = unwords . words

askInt :: String -> IO Int
askInt label = do
  putStr (label ++ ": ") >> hFlush stdout
  l <- getLine
  case readMaybe l of
    Just k | k >= 1 -> pure k
    _ -> putStrLn "  потрібне ціле число >= 1" >> askInt label

-- ---------------------------------------------------------------- заміри

bench :: [Int] -> IO ()
bench params = do
  let (n, m, seed) = case params of
        [a, b, c] -> (a, b, c)
        [a, b]    -> (a, b, 7)
        [a]       -> (a, 8 * a, 7)
        _         -> (300000, 2400000, 7)
  cores <- getNumProcessors
  printf "Випадковий граф: %d вершин, %d ребер; процесорів: %d\n" n (n + m) cores
  (g, tGen) <- timed (let g = randomGraph n m seed in evaluate (start g ! n) >> pure g)
  printf "Побудова графа: %.2f с\n" tGen

  (ref, tDij) <- timed (evaluate (dijkstra g 0))
  printf "Послідовний Дейкстра (еталон): %.3f с\n\n" tDij

  let ks = takeWhile (<= cores) (iterate (* 2) 1) ++ [cores | cores /= 1, not (isPow2 cores)]
  printf "%7s %8s %10s %12s %13s %9s\n" "потоків" "раундів" "час, с" "прискорення" "ефективність" "вірно"
  base <- newIORef Nothing
  forM_ ks $ \k -> do
    setNumCapabilities k
    -- кращий з трьох запусків, щоб зменшити вплив інших процесів
    runs <- mapM (const (timed (parallelBellmanFord k g 0))) [1 :: Int, 2, 3]
    let (res, sec) = foldr1 (\a b -> if snd a <= snd b then a else b) runs
    t1 <- maybe sec id <$> readIORef base
    when (k == 1) (writeIORef base (Just sec))
    let sp = t1 / sec
    printf "%7d %8d %10.3f %11.2fx %12.0f%% %9s\n"
      k (rounds res) sec sp (100 * sp / fromIntegral k)
      (if dist res == ref then "так" else "НІ")
  where
    isPow2 x = x > 0 && until (\y -> y >= x) (* 2) 1 == x

timed :: IO a -> IO (a, Double)
timed act = do
  t0 <- getMonotonicTime
  x <- act
  t1 <- getMonotonicTime
  pure (x, t1 - t0)

