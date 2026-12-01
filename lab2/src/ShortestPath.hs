{-# LANGUAGE BangPatterns #-}
-- | Пошук найкоротших шляхів з однієї вершини.
--
--   * 'parallelBellmanFord' — паралельна версія на k потоках;
--   * 'dijkstra' — звичайний послідовний алгоритм, для перевірки результату.
module ShortestPath
  ( infinity
  , Result (..)
  , parallelBellmanFord
  , dijkstra
  , pathTo
  ) where

import Control.Concurrent (forkOn)
import Control.Concurrent.MVar
import Control.Monad (forM, when)
import Control.Monad.ST (ST)
import Data.Array.ST (STUArray, runSTUArray)
import qualified Data.Array.ST as ST
import Data.Array.Base (unsafeAt, unsafeRead, unsafeWrite)
import Data.Array.IO (IOUArray, newArray, freeze)
import Data.Array.Unboxed
import Data.IORef
import qualified Data.Set as S

import Graph

infinity :: Int
infinity = maxBound `div` 2

data Result = Result
  { dist   :: UArray Int Int   -- відстань від джерела (infinity — недосяжна)
  , parent :: UArray Int Int   -- попередня вершина на шляху (-1 — немає)
  , rounds :: Int              -- кількість раундів (для Беллмана–Форда)
  }

-- | Паралельний алгоритм Беллмана–Форда.
--
--   Вершини ділимо на k рівних відрізків, кожен відрізок обробляє свій потік.
--   За один раунд кожна вершина v дивиться на свої вхідні ребра (u, w)
--   і бере мінімум dist[u] + w. Потоки читають масив поточних відстаней
--   (тільки читання) і пишуть у масив нових відстаней (кожен лише свою частину),
--   тому синхронізація потрібна тільки в кінці раунду.
--   Раунди повторюються, поки хоч одна відстань змінюється (не більше n-1).
parallelBellmanFord :: Int -> Graph -> Int -> IO Result
parallelBellmanFord k g src = do
  let n = vertices g
      chunks = [ (i * n `div` k, (i + 1) * n `div` k - 1) | i <- [0 .. k - 1] ]
  cur  <- newArray (0, n - 1) infinity :: IO (IOUArray Int Int)
  nxt  <- newArray (0, n - 1) infinity :: IO (IOUArray Int Int)
  par  <- newArray (0, n - 1) (-1)     :: IO (IOUArray Int Int)
  unsafeWrite cur src 0
  unsafeWrite nxt src 0
  bufs <- newIORef (cur, nxt)
  roundsRef <- newIORef 0

  let loop r = do
        (c, nx) <- readIORef bufs
        -- запускаємо k потоків, кожен повертає "чи змінилось щось у моїй частині"
        dones <- forM (zip [0 ..] chunks) $ \(t, (lo, hi)) -> do
          done <- newEmptyMVar
          _ <- forkOn t (relaxRange g c nx par lo hi >>= putMVar done)
          pure done
        changed <- or <$> mapM takeMVar dones   -- бар'єр: чекаємо всі потоки
        writeIORef bufs (nx, c)                  -- нові відстані стають поточними
        writeIORef roundsRef r
        when (changed && r < n - 1) (loop (r + 1))
  loop 1

  (final, _) <- readIORef bufs
  d <- freeze final
  p <- freeze par
  Result d p <$> readIORef roundsRef

-- | Один раунд для вершин lo..hi. Повертає True, якщо хоча б одна відстань зменшилась.
relaxRange :: Graph -> IOUArray Int Int -> IOUArray Int Int -> IOUArray Int Int
           -> Int -> Int -> IO Bool
relaxRange g cur nxt par lo hi = go lo False
  where
    st = start g; fr = from g; wt = weight g
    go :: Int -> Bool -> IO Bool
    go !v !changed
      | v > hi = pure changed
      | otherwise = do
          old <- unsafeRead cur v
          let edges :: Int -> Int -> Int -> IO (Int, Int)
              edges !e !best !bp
                | e >= unsafeAt st (v + 1) = pure (best, bp)
                | otherwise = do
                    du <- unsafeRead cur (unsafeAt fr e)
                    let cand = du + unsafeAt wt e
                    if du < infinity && cand < best
                      then edges (e + 1) cand (unsafeAt fr e)
                      else edges (e + 1) best bp
          (best, bp) <- edges (unsafeAt st v) old (-1)
          unsafeWrite nxt v best
          if best < old
            then unsafeWrite par v bp >> go (v + 1) True
            else go (v + 1) changed

-- | Послідовний алгоритм Дейкстри (черга з пріоритетом на Data.Set).
dijkstra :: Graph -> Int -> UArray Int Int
dijkstra g src = runSTUArray $ do
  d <- ST.newArray (0, n - 1) infinity
  ST.writeArray d src 0
  let go q = case S.minView q of
        Nothing -> pure ()
        Just ((du, u), q') -> do
          cur <- ST.readArray d u
          if du > cur then go q' else do
            q'' <- relax d du q' (out ! u)
            go q''
  go (S.singleton (0, src))
  pure d
  where
    n = vertices g
    -- у графі зберігаються вхідні ребра, тому один раз будуємо вихідні
    out :: Array Int [(Int, Int)]
    out = accumArray (flip (:)) [] (0, n - 1)
            [ (u, (v, w)) | v <- [0 .. n - 1], (u, w) <- inEdges g v ]
    relax :: STUArray s Int Int -> Int -> S.Set (Int, Int) -> [(Int, Int)] -> ST s (S.Set (Int, Int))
    relax _ _ q [] = pure q
    relax d du q ((v, w) : rest) = do
      dv <- ST.readArray d v
      if du + w < dv
        then ST.writeArray d v (du + w) >> relax d du (S.insert (du + w, v) q) rest
        else relax d du q rest

-- | Відновлює шлях від джерела до t за масивом попередників.
pathTo :: Result -> Int -> [Int]
pathTo res t
  | dist res ! t >= infinity = []
  | otherwise = reverse (walk t)
  where
    walk v = let p = parent res ! v in if p < 0 then [v] else v : walk p

