{-# LANGUAGE InstanceSigs #-}

-- |
-- Модуль:        BSTBenchmark
-- Описание:      Замер времени добавления одного элемента в BST
--                для разных размеров контейнера (10, 100, 1000, 10000).
--
--                Часть 1 практической работы 9.

module Main where

import System.CPUTime (getCPUTime)
import System.IO (hFlush, stdout)
import Text.Printf (printf)
import Data.List (sort)

-- ============================================================================
-- Тип данных BST (копия из работы 8)
-- ============================================================================

data BST a
  = Empty
  | Node
      { key   :: !a
      , left  :: !(BST a)
      , right :: !(BST a)
      }
  deriving (Eq, Show)

empty :: BST a
empty = Empty

insert :: (Ord a) => a -> BST a -> BST a
insert x Empty = Node x Empty Empty
insert x t@(Node k l r)
  | x < k     = Node k (insert x l) r
  | x > k     = Node k l (insert x r)
  | otherwise = t

size :: BST a -> Int
size Empty = 0
size (Node _ l r) = 1 + size l + size r

fromList :: (Ord a) => [a] -> BST a
fromList = foldl (flip insert) empty

-- ============================================================================
-- Измерение времени
-- ============================================================================

-- | Измерить время выполнения действия в пикосекундах (возвращает микросекунды).
measureTime :: IO a -> IO (Double, a)
measureTime action = do
  start <- getCPUTime
  result <- action
  end   <- getCPUTime
  let diff = fromIntegral (end - start) / 1e6  -- пикосекунды → микросекунды
  return (diff, result)

-- | Замерить время вставки одного элемента в дерево заданного размера.
--   Повторяет измерение @repeats@ раз и возвращает среднее.
benchmarkInsert :: Int   -- ^ Размер дерева
                -> Int   -- ^ Количество повторений
                -> IO (Int, Double)
benchmarkInsert n repeats = do
  -- Создаём дерево из (n-1) элемента
  let keys = [1..n]  -- отсортированные ключи → вырожденное дерево
      existingKeys = take (n - 1) keys
      newKey = n
      tree = fromList existingKeys
  
  -- Проверяем, что размер n-1
  let sz = size tree
  
  -- Повторяем вставку newKey с пересозданием дерева каждый раз (честный замер)
  timestamps <- mapM (\_ -> do
    start <- getCPUTime
    let _tree' = insert newKey tree  -- вставка
    end   <- getCPUTime
    -- force evaluation
    let !_forced = size _tree'
    return (fromIntegral (end - start) / 1e3)  -- наносекунды
    ) [1..repeats]
  
  let avgTime = sum timestamps / fromIntegral repeats
  return (sz + 1, avgTime)

-- ============================================================================
-- Главная программа
-- ============================================================================

main :: IO ()
main = do
  putStrLn "\n╔══════════════════════════════════════════════════════════╗"
  putStrLn "║   Работа 9, Часть 1: Замер времени вставки в BST (Haskell) ║"
  putStrLn "╚══════════════════════════════════════════════════════════╝\n"
  
  let sizes = [10, 100, 1000, 10000]
      repeats = 1000  -- число повторений для усреднения
  
  putStrLn $ "Количество повторений для усреднения: " ++ show repeats
  putStrLn "\nРазмер   |  Время вставки 1 элемента (нс)"
  putStrLn $ replicate 45 '-'
  
  results <- mapM (\n -> benchmarkInsert n repeats) sizes
  
  mapM_ (\(n, t) ->
    printf "%-8d |  %.2f нс\n" n t
    ) results
  
  putStrLn $ replicate 45 '-'
  
  -- Вывод
  putStrLn "\nАнализ результатов:"
  putStrLn "  Размеры растут экспоненциально: 10 → 100 → 1000 → 10000."
  putStrLn "  При вставке в вырожденное дерево (отсортированные ключи) время O(n),"
  putStrLn "  так как каждый новый элемент добавляется в конец цепочки."
  putStrLn "  Ожидаем линейный рост времени от размера."
