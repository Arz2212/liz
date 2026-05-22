{-# LANGUAGE InstanceSigs #-}

-- |
-- Модуль:        BST
-- Описание:      Реализация бинарного дерева поиска (Binary Search Tree)
--                с монадическим интерфейсом для последовательного
--                изменения состояния (контекста) дерева.
--                Предназначен для замены контейнера (std::vector) в проекте
--                системы сетевых сообщений (MessageRegister) в работе 9.
--
-- Вариант 2:     Бинарное дерево поиска.
--
-- Бинарное дерево поиска — это бинарное дерево, в котором для каждого узла
-- выполняется свойство: все ключи в левом поддереве меньше ключа узла,
-- а все ключи в правом поддереве — больше (или равны, в зависимости от
-- реализации). В данной реализации дубликаты ключей не допускаются.
module BST
  ( -- * Тип данных
    BST (..),

    -- * Базовые операции
    empty,
    insert,
    search,
    delete,
    size,
    height,
    toList,
    fromList,

    -- * Предикаты
    isEmpty,
    contains,

    -- * Монадический интерфейс
    BSTState (..),
    runBST,
    execBST,
    evalBST,
    insertM,
    deleteM,
    searchM,
    sizeM,
    toListM,
    fromListM,

    -- * Вспомогательные операции
    minimumBST,
    maximumBST,
    inOrder,
    preOrder,
    postOrder,
  )
where

import Control.Monad (when)
import Data.Maybe (isJust)

-- ============================================================================
-- Тип данных: Бинарное дерево поиска
-- ============================================================================

-- | Бинарное дерево поиска, параметризованное типом ключа @a@.
--   Требуется Ord a для операций вставки, поиска и удаления.
data BST a
  = -- | Пустое дерево
    Empty
  | -- | Узел дерева: ключ, левое поддерево, правое поддерево
    Node
      { key   :: !a       -- ^ Ключ (значение) в узле
      , left  :: !(BST a) -- ^ Левое поддерево (ключи меньше key)
      , right :: !(BST a) -- ^ Правое поддерево (ключи больше key)
      }
  deriving (Eq)

-- ============================================================================
-- Экземпляр Show: вывод содержимого дерева в консоль
-- ============================================================================

instance (Show a) => Show (BST a) where
  show :: BST a -> String
  show Empty = "Empty"
  show tree =
    "BST [" ++ unwords (map show (inOrder tree)) ++ "]"

-- ============================================================================
-- Базовые операции
-- ============================================================================

-- | Создать пустое дерево.
empty :: BST a
empty = Empty

-- | Проверить, пусто ли дерево.
isEmpty :: BST a -> Bool
isEmpty Empty = True
isEmpty _     = False

-- | Вставить ключ в дерево. Дубликаты не добавляются.
--   Сложность: O(h), где h — высота дерева.
insert :: (Ord a) => a -> BST a -> BST a
insert x Empty = Node x Empty Empty
insert x t@(Node k l r)
  | x < k     = Node k (insert x l) r
  | x > k     = Node k l (insert x r)
  | otherwise = t  -- ключ уже существует

-- | Найти ключ в дереве. Возвращает @Just x@ если ключ найден,
--   @Nothing@ иначе.
search :: (Ord a) => a -> BST a -> Bool
search _ Empty = False
search x (Node k l r)
  | x < k     = search x l
  | x > k     = search x r
  | otherwise = True

-- | Проверить, содержится ли ключ в дереве.
--   Синоним для @search@ с булевым результатом.
contains :: (Ord a) => a -> BST a -> Bool
contains = search

-- | Удалить ключ из дерева. Если ключ не найден, дерево не меняется.
delete :: (Ord a) => a -> BST a -> BST a
delete _ Empty = Empty
delete x (Node k l r)
  | x < k = Node k (delete x l) r
  | x > k = Node k l (delete x r)
  | otherwise = merge l r  -- x == k: удаляем этот узел
  where
    -- Слить два поддерева после удаления корня
    merge :: BST a -> BST a -> BST a
    merge Empty r' = r'
    merge l' Empty = l'
    merge l' r' =
      let (minKey, rightWithoutMin) = extractMin r'
      in Node minKey l' rightWithoutMin

    -- Извлечь минимальный ключ из дерева (и вернуть дерево без него)
    extractMin :: BST a -> (a, BST a)
    extractMin (Node k Empty r') = (k, r')
    extractMin (Node k l' r') =
      let (m, l'') = extractMin l'
      in (m, Node k l'' r')
    extractMin Empty = error "extractMin: Empty tree"

-- | Размер дерева (количество узлов).
size :: BST a -> Int
size Empty = 0
size (Node _ l r) = 1 + size l + size r

-- | Высота дерева (длина самого длинного пути от корня до листа).
height :: BST a -> Int
height Empty = 0
height (Node _ l r) = 1 + max (height l) (height r)

-- | Минимальный ключ в дереве.
minimumBST :: BST a -> Maybe a
minimumBST Empty = Nothing
minimumBST (Node k Empty _) = Just k
minimumBST (Node _ l _) = minimumBST l

-- | Максимальный ключ в дереве.
maximumBST :: BST a -> Maybe a
maximumBST Empty = Nothing
maximumBST (Node k _ Empty) = Just k
maximumBST (Node _ _ r) = maximumBST r

-- | Преобразовать дерево в список (центрированный/симметричный обход — inorder).
toList :: BST a -> [a]
toList = inOrder

-- | Создать дерево из списка ключей.
fromList :: (Ord a) => [a] -> BST a
fromList = foldl (flip insert) empty

-- ============================================================================
-- Обходы дерева
-- ============================================================================

-- | Центрированный (inorder) обход: левое поддерево → корень → правое поддерево.
--   Даёт элементы в порядке возрастания ключей.
inOrder :: BST a -> [a]
inOrder Empty = []
inOrder (Node k l r) = inOrder l ++ [k] ++ inOrder r

-- | Прямой (preorder) обход: корень → левое поддерево → правое поддерево.
preOrder :: BST a -> [a]
preOrder Empty = []
preOrder (Node k l r) = k : preOrder l ++ preOrder r

-- | Обратный (postorder) обход: левое поддерево → правое поддерево → корень.
postOrder :: BST a -> [a]
postOrder Empty = []
postOrder (Node k l r) = postOrder l ++ postOrder r ++ [k]

-- ============================================================================
-- Монадический интерфейс: State-монада над BST
-- ============================================================================

-- | Тип-обёртка для монадических операций над BST.
--   @BSTState a@ представляет вычисление, которое принимает текущее состояние
--   BST и возвращает пару (результат, новое состояние BST).
--
--   Это позволяет последовательно менять дерево операциями добавления/удаления,
--   передавая изменённый контекст от операции к операции.
newtype BSTState a = BSTState
  { runBSTState :: BST Int -> (a, BST Int)
  }

-- | Запустить монадическое вычисление и вернуть (результат, конечное дерево).
runBST :: BSTState a -> BST Int -> (a, BST Int)
runBST = runBSTState

-- | Запустить монадическое вычисление и вернуть только конечное дерево.
execBST :: BSTState a -> BST Int -> BST Int
execBST m = snd . runBSTState m

-- | Запустить монадическое вычисление и вернуть только результат.
evalBST :: BSTState a -> BST Int -> a
evalBST m = fst . runBSTState m

instance Functor BSTState where
  fmap :: (a -> b) -> BSTState a -> BSTState b
  fmap f (BSTState g) = BSTState $ \s ->
    let (a, s') = g s
    in (f a, s')

instance Applicative BSTState where
  pure :: a -> BSTState a
  pure a = BSTState $ \s -> (a, s)

  (<*>) :: BSTState (a -> b) -> BSTState a -> BSTState b
  BSTState f <*> BSTState g = BSTState $ \s ->
    let (h, s')  = f s
        (a, s'') = g s'
    in (h a, s'')

instance Monad BSTState where
  (>>=) :: BSTState a -> (a -> BSTState b) -> BSTState b
  BSTState m >>= k = BSTState $ \s ->
    let (a, s') = m s
    in runBSTState (k a) s'

-- | Монадическая вставка ключа в текущее состояние дерева.
insertM :: Int -> BSTState ()
insertM x = BSTState $ \t -> ((), insert x t)

-- | Монадическое удаление ключа из текущего состояния дерева.
deleteM :: Int -> BSTState ()
deleteM x = BSTState $ \t -> ((), delete x t)

-- | Монадический поиск ключа в текущем состоянии дерева.
searchM :: Int -> BSTState Bool
searchM x = BSTState $ \t -> (search x t, t)

-- | Монадическое получение размера дерева (не меняет состояние).
sizeM :: BSTState Int
sizeM = BSTState $ \t -> (size t, t)

-- | Монадическое преобразование дерева в список (inorder).
toListM :: BSTState [Int]
toListM = BSTState $ \t -> (toList t, t)

-- | Монадическое создание дерева из списка.
fromListM :: [Int] -> BSTState ()
fromListM xs = BSTState $ \t -> ((), foldl (flip insert) t xs)
