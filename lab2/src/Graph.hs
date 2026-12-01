-- | Зважений орієнтований граф у компактному вигляді (CSR).
--   Для кожної вершини v зберігаються ВХІДНІ ребра (u -> v, w):
--   так кожен потік оновлює лише "свої" вершини і не заважає іншим.
module Graph
  ( Graph (..)
  , fromEdges
  , readNamedGraph
  , randomGraph
  , inEdges
  ) where

import Control.Monad.ST (ST)
import Data.Array.ST (STUArray, newArray, readArray, writeArray, runSTUArray, thaw)
import Data.Array.Unboxed
import Data.Char (isSpace)
import Data.List (sortOn)
import Data.Word (Word64)
import Data.Bits (shiftR)
import qualified Data.Map.Strict as M
import Control.Monad (forM_)

data Graph = Graph
  { vertices :: !Int
  , start    :: !(UArray Int Int)   -- вхідні ребра v: індекси start!v .. start!(v+1)-1
  , from     :: !(UArray Int Int)   -- початок ребра
  , weight   :: !(UArray Int Int)   -- вага ребра (> 0)
  }

-- | Будує граф з n вершинами (0..n-1) зі списку орієнтованих ребер (u, v, w).
fromEdges :: Int -> [(Int, Int, Int)] -> Graph
fromEdges n es = Graph n st fr wt
  where
    m = length es
    -- скільки ребер входить у кожну вершину
    deg :: UArray Int Int
    deg = accumArray (+) 0 (0, n - 1) [(v, 1) | (_, v, _) <- es]
    st :: UArray Int Int
    st = listArray (0, n) (scanl (+) 0 (elems deg))
    -- розкладаємо ребра по "кошиках" вершин
    (fr, wt) = (place (\(u, _, _) -> u), place (\(_, _, w) -> w))
    place :: ((Int, Int, Int) -> Int) -> UArray Int Int
    place sel = runSTUArray $ do
      out <- newArray (0, max 0 (m - 1)) 0
      pos <- copyOf st   -- куди класти наступне ребро для кожної вершини
      forM_ es $ \e@(_, v, _) -> do
        p <- readArray pos v
        writeArray out p (sel e)
        writeArray pos v (p + 1)
      pure out

copyOf :: UArray Int Int -> ST s (STUArray s Int Int)
copyOf = thaw

inEdges :: Graph -> Int -> [(Int, Int)]
inEdges g v = [(from g ! e, weight g ! e) | e <- [start g ! v .. start g ! (v + 1) - 1]]

-- | Читає неорієнтований граф з файлу рядками "Вершина1 Вершина2 вага".
--   Порожні рядки та рядки з # пропускаються. Повертає граф і назви вершин.
readNamedGraph :: FilePath -> IO (Graph, [String])
readNamedGraph path = do
  ls <- lines <$> readFile path
  let triples = [ (a, b, read w) | l <- ls
                , let t = dropWhile isSpace l, not (null t), take 1 t /= "#"
                , [a, b, w] <- [words t] ]
      names = foldl' (\mp (a, b, _) -> add b (add a mp)) M.empty triples
      add k mp = if M.member k mp then mp else M.insert k (M.size mp) mp
      idx k = names M.! k
      es = concat [ [(idx a, idx b, w), (idx b, idx a, w)] | (a, b, w) <- triples ]
      byId = map fst (sortOn snd (M.toList names))
  pure (fromEdges (M.size names) es, byId)

-- | Випадковий зв'язний граф: кільце 0 -> 1 -> ... -> n-1 -> 0 плюс m випадкових ребер.
--   Генератор — простий лінійний конгруентний (результат однаковий при однаковому seed).
randomGraph :: Int -> Int -> Int -> Graph
randomGraph n m seed = fromEdges n (ring ++ take m (go (next (fromIntegral seed))))
  where
    next :: Word64 -> Word64
    next x = x * 6364136223846793005 + 1442695040888963407
    rnd :: Word64 -> Int -> Int
    rnd x k = fromIntegral (x `shiftR` 24) `mod` k
    ring = [ (i, (i + 1) `mod` n, 50 + i `mod` 50) | i <- [0 .. n - 1] ]
    go s1 = let s2 = next s1; s3 = next s2
            in (rnd s1 n, rnd s2 n, 1 + rnd s3 100) : go (next s3)
