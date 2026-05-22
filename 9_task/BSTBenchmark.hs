{-# LANGUAGE BangPatterns #-}
-- |
-- Модуль:        BSTBenchmark
-- Описание:      Замер времени добавления одного элемента в BST
--                для разных размеров контейнера (10, 100, 1000, 10000).
--                Часть 1 практической работы 9.

module Main where

import System.CPUTime (getCPUTime)
import Text.Printf (printf)

-- ============================================================================
-- Тип данных BST (строгое поле key с !)
-- ============================================================================

data BST a = Empty | Node { key :: !a, left :: !(BST a), right :: !(BST a) }
  deriving Show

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

-- Принудительно вычислить всё дерево
forceTree :: BST a -> ()
forceTree Empty = ()
forceTree (Node _ l r) = forceTree l `seq` forceTree r

-- ============================================================================
-- Измерение времени
-- ============================================================================

main :: IO ()
main = do
  putStrLn "\n╔══════════════════════════════════════════════════════════╗"
  putStrLn "║   Работа 9, Часть 1: Замер времени вставки в BST (Haskell) ║"
  putStrLn "╚══════════════════════════════════════════════════════════╝\n"

  let sizes   = [10, 100, 1000, 10000]
      repeats = 500

  putStrLn $ "Повторений для усреднения: " ++ show repeats
  putStrLn "\nРазмер   |  Время вставки 1 элемента (нс)"
  putStrLn $ replicate 45 '-'

  mapM_ (\n -> do
    let keys = [1..n]
        existingKeys = init keys   -- [1..n-1]
        newKey       = n
        !tree       = fromList existingKeys  -- строим и форсируем дерево
    -- Принудительно обходим дерево чтобы гарантировать вычисленность
    let !_ = forceTree tree

    -- Многократный замер
    let loop 0 total = return total
        loop i total = do
          start <- getCPUTime
          let !tree' = insert newKey tree
              !_      = forceTree tree'
          end   <- getCPUTime
          let dt = fromIntegral (end - start) / 1e3  -- нс
          loop (i-1) (total + dt)

    totalNs <- loop repeats 0.0
    let avgNs = totalNs / fromIntegral repeats
    printf "%-8d |  %.2f нс\n" n avgNs
    ) sizes

  putStrLn $ replicate 45 '-'

  putStrLn "\nАнализ:"
  putStrLn "  - Вырожденное дерево (отсортированные ключи): время O(n)."
  putStrLn "  - Рост от 10 до 10000 ~ в 1000 раз (линейный)."
  putStrLn "  - Результаты показывают характер зависимости:"
  putStrLn "    каждый новый элемент проходит всю глубину дерева."
