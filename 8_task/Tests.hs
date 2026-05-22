-- |
-- Модуль:     Tests
-- Описание:   Тесты для модуля BST — бинарного дерева поиска
--             и его монадического интерфейса.
--
-- Тесты покрывают:
--   - Базовые операции: insert, search, delete, size, height
--   - Обходы дерева: inOrder, preOrder, postOrder
--   - Монадический интерфейс: insertM, deleteM, searchM, runBST, execBST
--   - Краевые случаи: пустое дерево, дубликаты, большие наборы данных

module Main where

import BST

-- ============================================================================
-- Простой фреймворк для тестирования
-- ============================================================================

-- | Тип результата одного теста.
data TestResult
  = Pass String      -- ^ Тест пройден
  | Fail String String -- ^ Тест не пройден: имя, причина

instance Show TestResult where
  show (Pass name)    = "  [PASS] " ++ name
  show (Fail name msg) = "  [FAIL] " ++ name ++ "\n          Причина: " ++ msg

-- | Запустить список тестов.
runTests :: String -> [IO TestResult] -> IO ()
runTests title tests = do
  putStrLn $ "\n========== " ++ title ++ " =========="
  results <- sequence tests
  let passed = length [() | Pass _ <- results]
      failed = length [() | Fail _ _ <- results]
      total  = length results
  mapM_ print results
  putStrLn $ replicate 50 '-'
  putStrLn $ "Итого: " ++ show total ++ " тестов, " ++ show passed ++ " пройдено, " ++ show failed ++ " не пройдено"
  putStrLn ""

-- | Утверждение: условие истинно.
assertBool :: String -> Bool -> IO TestResult
assertBool name True  = return $ Pass name
assertBool name False = return $ Fail name "условие ложно (ожидалось True)"

-- | Утверждение: равенство значений.
assertEqual :: (Eq a, Show a) => String -> a -> a -> IO TestResult
assertEqual name expected actual
  | expected == actual = return $ Pass name
  | otherwise = return $ Fail name $
      "ожидалось: " ++ show expected ++ ", получено: " ++ show actual

-- ============================================================================
-- Тесты базовых операций
-- ============================================================================

testEmpty :: IO [TestResult]
testEmpty = sequence
  [ assertBool "Пустое дерево — empty" (isEmpty empty)
  , assertEqual "Размер пустого дерева" (0 :: Int) (size empty)
  , assertEqual "Высота пустого дерева" (0 :: Int) (height empty)
  , assertBool "Поиск в пустом дереве возвращает False" (not $ search 5 empty)
  , assertEqual "toList пустого дерева" ([] :: [Int]) (toList empty)
  ]

testInsert :: IO [TestResult]
testInsert = do
  let t1 = insert 10 empty
  let t2 = insert 5 t1
  let t3 = insert 15 t2
  let t4 = insert 3 t3
  let t5 = insert 7 t4
  let t6 = insert 12 t5
  let t7 = insert 18 t6
  sequence
    [ assertBool "Вставка 10 в пустое дерево — не пусто" (not $ isEmpty t1)
    , assertEqual "Размер после вставки 10" (1 :: Int) (size t1)
    , assertBool "Поиск 10 после вставки" (search 10 t1)
    , assertEqual "Размер после 7 вставок" (7 :: Int) (size t7)
    , assertBool "Поиск существующего элемента (5)" (search 5 t7)
    , assertBool "Поиск существующего элемента (12)" (search 12 t7)
    , assertBool "Поиск несуществующего элемента (99)" (not $ search 99 t7)
    , assertBool "Поиск существующего элемента (18)" (search 18 t7)
    , assertEqual "Обход inOrder (отсортированный порядок)"
        [3, 5, 7, 10, 12, 15, 18] (inOrder t7)
    ]

testDuplicates :: IO [TestResult]
testDuplicates = do
  let t1 = insert 10 empty
  let t2 = insert 10 t1
  let t3 = insert 10 t2
  sequence
    [ assertEqual "Дубликат не увеличивает размер" (1 :: Int) (size t2)
    , assertEqual "Трижды вставлен дубликат — размер = 1" (1 :: Int) (size t3)
    , assertBool "Дубликат присутствует в дереве" (search 10 t3)
    ]

testDelete :: IO [TestResult]
testDelete = do
  let t0 = fromList [10, 5, 15, 3, 7, 12, 18]
  let t1 = delete 3 t0   -- удаляем лист
  let t2 = delete 7 t0   -- удаляем узел с одним потомком
  let t3 = delete 5 t0   -- удаляем узел с двумя потомками
  let t4 = delete 10 t0  -- удаляем корень
  let t5 = delete 99 t0  -- удаляем несуществующий элемент
  sequence
    [ assertEqual "Размер после удаления листа (3)" (6 :: Int) (size t1)
    , assertBool "Удалённый лист не найден" (not $ search 3 t1)
    , assertBool "Остальные элементы на месте после удаления листа" (search 10 t1 && search 5 t1 && search 15 t1)
    , assertEqual "Размер после удаления узла с одним потомком (7)" (6 :: Int) (size t2)
    , assertBool "После удаления 7 — оставшиеся элементы" (search 10 t2 && search 15 t2)
    , assertEqual "Размер после удаления узла с двумя потомками (5)" (6 :: Int) (size t3)
    , assertBool "После удаления 5 — поддерево перестроено" (search 10 t3 && search 3 t3 && search 7 t3)
    , assertEqual "Размер после удаления корня" (6 :: Int) (size t4)
    , assertBool "После удаления корня 10 — корень заменён" (not $ search 10 t4)
    , assertEqual "Удаление несуществующего не меняет размер" (7 :: Int) (size t5)
    , assertEqual "Удаление несуществующего сохраняет дерево" (inOrder t0) (inOrder t5)
    ]

testMinMax :: IO [TestResult]
testMinMax = do
  let t = fromList [10, 5, 15, 3, 7, 12, 18]
      e = empty :: BST Int
  sequence
    [ assertEqual "Минимум дерева" (Just 3) (minimumBST t)
    , assertEqual "Максимум дерева" (Just 18) (maximumBST t)
    , assertEqual "Минимум пустого дерева" Nothing (minimumBST e)
    , assertEqual "Максимум пустого дерева" Nothing (maximumBST e)
    ]

testHeight :: IO [TestResult]
testHeight = do
  -- Вырожденное дерево (вставка по возрастанию) — высота = количеству элементов
  let degenerate = fromList [1, 2, 3, 4, 5]
  -- Сбалансированное (насколько возможно) дерево
  let balanced = fromList [3, 1, 5, 2, 4]  -- порядок важен: корень 3
      e = empty :: BST Int
  sequence
    [ assertEqual "Высота вырожденного дерева" (5 :: Int) (height degenerate)
    , assertBool "Высота сбалансированного дерева < 5" (height balanced < 5)
    , assertEqual "Высота пустого дерева" (0 :: Int) (height e)
    , assertEqual "Высота одного узла" (1 :: Int) (height (Node 1 Empty Empty))
    ]

testTraversals :: IO [TestResult]
testTraversals = do
  let t = fromList [4, 2, 6, 1, 3, 5, 7]
  sequence
    [ assertEqual "inOrder: отсортированный порядок" [1, 2, 3, 4, 5, 6, 7] (inOrder t)
    , assertEqual "preOrder: корень, левое, правое" [4, 2, 1, 3, 6, 5, 7] (preOrder t)
    , assertEqual "postOrder: левое, правое, корень" [1, 3, 2, 5, 7, 6, 4] (postOrder t)
    ]

testShow :: IO [TestResult]
testShow = do
  sequence
    [ assertEqual "Show пустого дерева" "Empty" (show (empty :: BST Int))
    , let t = fromList [3, 1, 2]
      in assertEqual "Show дерева [1,2,3]" "BST [1 2 3]" (show t)
    ]

testFromList :: IO [TestResult]
testFromList = do
  let t = fromList [5, 3, 8, 1, 4, 7, 9]
  sequence
    [ assertEqual "fromList: размер" (7 :: Int) (size t)
    , assertEqual "fromList: inorder отсортирован" [1, 3, 4, 5, 7, 8, 9] (inOrder t)
    , assertBool "fromList: все элементы присутствуют"
        (all (\x -> search x t) [5, 3, 8, 1, 4, 7, 9])
    ]

testLargeDataset :: IO [TestResult]
testLargeDataset = do
  let n = 1000
  let keys = [1..n]
  let t = fromList keys  -- вырожденный случай: вставка по возрастанию
  -- Но это всё равно валидное BST
  sequence
    [ assertEqual "1000 элементов: размер" (n :: Int) (size t)
    , assertBool "1000 элементов: поиск 500" (search 500 t)
    , assertBool "1000 элементов: поиск 1" (search 1 t)
    , assertBool "1000 элементов: поиск 1000" (search 1000 t)
    , assertBool "1000 элементов: поиск несуществующего" (not $ search 1001 t)
    , assertEqual "1000 элементов: inorder (1..1000)" [1..n] (inOrder t)
    ]

testDeleteAll :: IO [TestResult]
testDeleteAll = do
  let keys = [5, 3, 8, 1, 4, 7, 9, 2, 6]
  let t0 = fromList keys
  let tFinal = foldl (flip delete) t0 keys
  sequence
    [ assertBool "Удаление всех элементов: дерево пусто" (isEmpty tFinal)
    , assertEqual "Удаление всех элементов: размер 0" (0 :: Int) (size tFinal)
    ]

-- ============================================================================
-- Тесты монадического интерфейса
-- ============================================================================

testMonadBasic :: IO [TestResult]
testMonadBasic = do
  -- Последовательная вставка элементов в монадическом контексте
  let program = do
        insertM 10
        insertM 5
        insertM 15
        insertM 3
        insertM 7
        insertM 12
        insertM 18
        toListM
  let (result, finalTree) = runBST program empty
  sequence
    [ assertEqual "Монада: inorder после вставок" [3, 5, 7, 10, 12, 15, 18] result
    , assertEqual "Монада: размер дерева" (7 :: Int) (size finalTree)
    ]

testMonadSearchDelete :: IO [TestResult]
testMonadSearchDelete = do
  let program = do
        insertM 10
        insertM 20
        insertM 30
        found1 <- searchM 20
        deleteM 20
        found2 <- searchM 20
        sz <- sizeM
        return (found1, found2, sz)
  let ((found1, found2, sz), _) = runBST program empty
  sequence
    [ assertBool "Монада: поиск до удаления — найден" found1
    , assertBool "Монада: поиск после удаления — не найден" (not found2)
    , assertEqual "Монада: размер после удаления" (2 :: Int) sz
    ]

testMonadChain :: IO [TestResult]
testMonadChain = do
  -- Цепочка монадических операций: add → add → search → delete → add → search
  let program = do
        insertM 42
        insertM 17
        s1 <- searchM 42
        deleteM 42
        s2 <- searchM 42
        insertM 42
        s3 <- searchM 42
        lst <- toListM
        return (s1, s2, s3, lst)
  let ((s1, s2, s3, lst), _) = runBST program empty
  sequence
    [ assertBool "Цепочка: 42 найден после первого insertM" s1
    , assertBool "Цепочка: 42 не найден после deleteM" (not s2)
    , assertBool "Цепочка: 42 снова найден после повторного insertM" s3
    , assertEqual "Цепочка: итоговый список отсортирован" [17, 42] lst
    ]

testMonadFromList :: IO [TestResult]
testMonadFromList = do
  let program = do
        fromListM [5, 3, 8, 1, 4, 7, 9]
        lst <- toListM
        sz <- sizeM
        return (lst, sz)
  let ((lst, sz), _) = runBST program empty
  sequence
    [ assertEqual "Монада fromListM: inorder" [1, 3, 4, 5, 7, 8, 9] lst
    , assertEqual "Монада fromListM: размер" (7 :: Int) sz
    ]

testMonadEmpty :: IO [TestResult]
testMonadEmpty = do
  let e = empty :: BST Int
      (sz, tree) = runBST sizeM e
      (lst, _) = runBST toListM e
      (found, _) = runBST (searchM 42) e
  sequence
    [ assertEqual "Монада: sizeM на пустом дереве" (0 :: Int) sz
    , assertEqual "Монада: toListM на пустом дереве" ([] :: [Int]) lst
    , assertBool "Монада: searchM на пустом дереве — False" (not found)
    ]

testMonadExecEval :: IO [TestResult]
testMonadExecEval = do
  let program = do
        insertM 1
        insertM 2
        insertM 3
  let finalTree = execBST program empty
  let (sz, _) = runBST sizeM finalTree
  let sz' = evalBST sizeM finalTree
  sequence
    [ assertEqual "execBST: размер итогового дерева" (3 :: Int) (size finalTree)
    , assertEqual "evalBST: получен размер" (3 :: Int) sz'
    , assertEqual "Итоговый inorder" [1, 2, 3] (inOrder finalTree)
    ]

testMonadDuplicateInsert :: IO [TestResult]
testMonadDuplicateInsert = do
  let program = do
        insertM 10
        insertM 10
        insertM 10
        sz <- sizeM
        lst <- toListM
        return (sz, lst)
  let ((sz, lst), _) = runBST program empty
  sequence
    [ assertEqual "Монада: дубликаты не увеличивают размер" (1 :: Int) sz
    , assertEqual "Монада: дубликаты — один элемент в списке" [10] lst
    ]

testMonadLargeSequence :: IO [TestResult]
testMonadLargeSequence = do
  let n = 500
  let program = do
        sequence_ [insertM i | i <- [1..n]]
        sz <- sizeM
        foundFirst <- searchM 1
        foundLast <- searchM n
        foundMid <- searchM (n `div` 2)
        return (sz, foundFirst, foundLast, foundMid)
  let ((sz, f1, fl, fm), _) = runBST program empty
  sequence
    [ assertEqual "Монада 500: размер" (n :: Int) sz
    , assertBool "Монада 500: поиск 1" f1
    , assertBool "Монада 500: поиск 500" fl
    , assertBool "Монада 500: поиск 250" fm
    ]

-- ============================================================================
-- Тесты для контекста проекта (сетевые сообщения)
-- ============================================================================

-- | Имитация данных сообщения (как в C++ проекте).
--   Ключом в BST будет registrationTime (Double -> Int для простоты тестов).
--   В реальном проекте BST будет хранить более сложные значения.
data MockMessage = MockMessage
  { msgTime     :: Int      -- ^ время регистрации (ключ BST)
  , msgSender   :: String   -- ^ IP отправителя
  , msgReceiver :: String   -- ^ IP получателя
  , msgLength   :: Int      -- ^ длина сообщения
  , msgProtocol :: String   -- ^ протокол
  }
  deriving (Show, Eq, Ord)

testProjectContext :: IO [TestResult]
testProjectContext = do
  let msg1 = MockMessage 100 "192.168.1.1" "192.168.1.2" 200 "TCP"
      msg2 = MockMessage 101 "192.168.1.1" "192.168.1.3" 150 "UDP"
      msg3 = MockMessage 102 "192.168.1.1" "192.168.1.4" 100 "HTTP"
      msg4 = MockMessage 104 "10.0.0.1"    "255.255.255.255" 300 "UDP"
      msg5 = MockMessage 105 "172.16.0.1"  "224.0.0.1" 400 "IGMP"
  let t0 = empty
      t1 = insert msg1 t0
      t2 = insert msg2 t1
      t3 = insert msg3 t2
      t4 = insert msg4 t3
      t5 = insert msg5 t4
  sequence
    [ assertEqual "Контекст проекта: размер после 5 вставок" (5 :: Int) (size t5)
    , assertBool "Контекст проекта: поиск сообщения msg1" (search msg1 t5)
    , assertBool "Контекст проекта: поиск сообщения msg5" (search msg5 t5)
    , assertBool "Контекст проекта: несуществующее сообщение"
        (not $ search (MockMessage 999 "" "" 0 "") t5)
    , assertEqual "Контекст проекта: порядок сообщений по времени"
        [msg1, msg2, msg3, msg4, msg5] (inOrder t5)
    ]

-- ============================================================================
-- Главная функция запуска всех тестов
-- ============================================================================

main :: IO ()
main = do
  putStrLn "\n╔══════════════════════════════════════════════════════════╗"
  putStrLn "║   Тесты: Бинарное дерево поиска (BST) — Работа 8       ║"
  putStrLn "║   Вариант 2: Бинарное дерево поиска                    ║"
  putStrLn "╚══════════════════════════════════════════════════════════╝\n"

  -- Базовые операции
  runGroup "1. Пустое дерево" testEmpty
  runGroup "2. Вставка элементов" testInsert
  runGroup "3. Обработка дубликатов" testDuplicates
  runGroup "4. Удаление элементов" testDelete
  runGroup "5. Минимум и максимум" testMinMax
  runGroup "6. Высота дерева" testHeight
  runGroup "7. Обходы дерева" testTraversals
  runGroup "8. Экземпляр Show" testShow
  runGroup "9. fromList и toList" testFromList
  runGroup "10. Большой набор данных (1000)" testLargeDataset
  runGroup "11. Удаление всех элементов" testDeleteAll

  -- Монадический интерфейс
  runGroup "12. Монада: базовые вставки" testMonadBasic
  runGroup "13. Монада: поиск и удаление" testMonadSearchDelete
  runGroup "14. Монада: цепочка операций" testMonadChain
  runGroup "15. Монада: fromListM" testMonadFromList
  runGroup "16. Монада: пустое дерево" testMonadEmpty
  runGroup "17. Монада: execBST / evalBST" testMonadExecEval
  runGroup "18. Монада: дубликаты" testMonadDuplicateInsert
  runGroup "19. Монада: 500 элементов" testMonadLargeSequence

  -- Контекст проекта
  runGroup "20. Контекст проекта (сетевые сообщения)" testProjectContext

  putStrLn "\nВсе группы тестов выполнены.\n"

-- | Вспомогательная: запустить группу тестов и подсчитать результат.
runGroup :: String -> IO [TestResult] -> IO ()
runGroup title tests = do
  putStrLn $ "\n--- " ++ title ++ " ---"
  results <- tests
  let passed = length [() | Pass _ <- results]
      total  = length results
  mapM_ (putStrLn . ("  " ++) . show) results
  putStrLn $ "  >> " ++ show passed ++ "/" ++ show total ++ " пройдено"
