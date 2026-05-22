module Main where

import Task3A

check :: String -> Bool -> IO ()
check name True  = putStrLn $ "[PASS] " ++ name
check name False = putStrLn $ "[FAIL] " ++ name

main :: IO ()
main = do
  putStrLn "=== Задача 3А: Fraction Approximations ===\n"

  let a23 = take 10 $ fractionApproximations 2 3

  check "2/3: первое приближение = 0.7"
    (abs (a23 !! 0 - 0.7) < 1e-12)

  check "2/3: второе приближение = 0.67"
    (abs (a23 !! 1 - 0.67) < 1e-12)

  check "2/3: третье приближение = 0.667"
    (abs (a23 !! 2 - 0.667) < 1e-12)

  check "2/3: первые 6 совпадают с ожидаемыми"
    (let expected = [0.7, 0.67, 0.667, 0.6667, 0.66667, 0.666667]
     in all (\(e, a) -> abs (e - a) < 1e-12) (zip expected a23))

  let a13 = take 5 $ fractionApproximations 1 3
  check "1/3: [0.3, 0.33, 0.333, 0.3333, 0.33333]"
    (let expected = [0.3, 0.33, 0.333, 0.3333, 0.33333]
     in all (\(e, a) -> abs (e - a) < 1e-12) (zip expected a13))

  let a12 = take 5 $ fractionApproximations 1 2
  check "1/2: все = 0.5"
    (all (\a -> abs (a - 0.5) < 1e-12) a12)

  let a19 = take 3 $ fractionApproximations 1 9
  check "1/9: [0.1, 0.11, 0.111]"
    (let expected = [0.1, 0.11, 0.111]
     in all (\(e, a) -> abs (e - a) < 1e-12) (zip expected a19))

  putStrLn "\nГотово."
