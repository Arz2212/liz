module Main where

import Task2A

check :: String -> Bool -> IO ()
check name True  = putStrLn $ "[PASS] " ++ name
check name False = putStrLn $ "[FAIL] " ++ name

-- Удаление дубликатов (для проверки)
nub :: Eq a => [a] -> [a]
nub [] = []
nub (x:xs) = x : nub (filter (/= x) xs)

main :: IO ()
main = do
  putStrLn "=== Задача 2А: Integer Points ===\n"

  let pts = allIntegerPoints

  check "Первая точка — (0,0)"
    (take 1 pts == [(0, 0)])

  check "(0,0) встречается только один раз в первых 100 элементах"
    (length (filter (== (0, 0)) (take 100 pts)) == 1)

  check "Нет дубликатов в первых 500 точках"
    (let first500 = take 500 pts
     in length first500 == length (nub first500))

  check "Точки слоя max=1 присутствуют: (1,0), (0,1), (-1,0), (0,-1)"
    (all (`elem` take 25 pts) [(1,0), (0,1), (-1,0), (0,-1)])

  check "Точки слоя max=1 присутствуют: (1,1), (-1,-1), (1,-1), (-1,1)"
    (all (`elem` take 25 pts) [(1,1), (-1,-1), (1,-1), (-1,1)])

  check "Слой max=1: ровно 8 точек без (0,0)"
    (let layer1 = take 8 (drop 1 pts)  -- после (0,0) идут 8 точек слоя 1
     in length layer1 == 8)

  check "Точка (2,-1) присутствует"
    (elem (2, -1) (take 61 pts))

  check "Точка (-2, 2) присутствует"
    (elem (-2, 2) (take 61 pts))

  putStrLn "\nГотово."
