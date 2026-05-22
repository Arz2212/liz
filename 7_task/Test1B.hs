module Main where

import Task1B

check :: String -> Bool -> IO ()
check name True  = putStrLn $ "[PASS] " ++ name
check name False = putStrLn $ "[FAIL] " ++ name

main :: IO ()
main = do
  putStrLn "=== Задача 1Б: Harmonic Series ===\n"

  check "H_1 = 1.0"
    (abs (harmonicSeries !! 0 - 1.0) < 1e-12)

  check "H_2 = 1.5"
    (abs (harmonicSeries !! 1 - 1.5) < 1e-12)

  check "H_3 = 1 + 1/2 + 1/3 ≈ 1.83333..."
    (abs (harmonicSeries !! 2 - (1.0 + 1.0/2.0 + 1.0/3.0)) < 1e-12)

  check "H_4 = H_3 + 1/4 ≈ 2.08333..."
    (abs (harmonicSeries !! 3 - (harmonicSeries !! 2 + 1.0/4.0)) < 1e-12)

  check "Первые 5 элементов совпадают с ожидаемыми"
    (let expected = [1.0, 1.5, 1.8333333333333333, 2.083333333333333, 2.283333333333333]
         actual = take 5 harmonicSeries
     in all (\(e, a) -> abs (e - a) < 1e-12) (zip expected actual))

  check "Монотонность: каждый следующий > предыдущего (первые 100)"
    (and $ zipWith (<) (take 100 harmonicSeries) (drop 1 $ take 101 harmonicSeries))

  check "H_10 ≈ 2.9289682539682538"
    (abs (harmonicSeries !! 9 - 2.9289682539682538) < 1e-12)

  putStrLn "\nГотово."
