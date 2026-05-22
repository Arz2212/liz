module Main where

import Task5A

check :: String -> Bool -> IO ()
check name True  = putStrLn $ "[PASS] " ++ name
check name False = putStrLn $ "[FAIL] " ++ name

main :: IO ()
main = do
  putStrLn "=== Задача 5А: Finite Field (F_7) ===\n"

  let q = 7  -- поле F_7
  let a = mkFF 7 3   -- 3
  let b = mkFF 7 5   -- 5
  let z = zeroFF 7    -- 0
  let o = oneFF 7     -- 1

  check "3 + 5 = 1 (mod 7)"
    (addFF a b == mkFF 7 1)

  check "3 * 5 = 1 (mod 7), т.к. 15 ≡ 1"
    (mulFF a b == mkFF 7 1)

  check "-3 = 4 (mod 7), т.к. -3 ≡ 4"
    (negFF a == mkFF 7 4)

  check "3 + (-3) = 0"
    (addFF a (negFF a) == z)

  check "Обратный к 3 = 5 (т.к. 3*5 = 15 ≡ 1 mod 7)"
    (invFF a == mkFF 7 5)

  check "Обратный к 5 = 3"
    (invFF b == mkFF 7 3)

  check "3 * inv(3) = 1"
    (mulFF a (invFF a) == o)

  check "5 * inv(5) = 1"
    (mulFF b (invFF b) == o)

  check "a + 0 = a"
    (addFF a z == a)

  check "a * 1 = a"
    (mulFF a o == a)

  check "a * 0 = 0"
    (mulFF a z == z)

  -- Поле F_5
  putStrLn "\n=== Поле F_5 ===\n"

  let x = mkFF 5 2
  let y = mkFF 5 4

  check "F_5: 2 + 4 = 1"
    (addFF x y == mkFF 5 1)

  check "F_5: 2 * 4 = 3 (т.к. 8 ≡ 3 mod 5)"
    (mulFF x y == mkFF 5 3)

  check "F_5: -2 = 3"
    (negFF x == mkFF 5 3)

  check "F_5: inv(2) = 3 (т.к. 2*3=6≡1 mod 5)"
    (invFF x == mkFF 5 3)

  check "F_5: inv(4) = 4 (т.к. 4*4=16≡1 mod 5)"
    (invFF y == mkFF 5 4)

  -- Поле F_13
  putStrLn "\n=== Поле F_13 ===\n"

  let u = mkFF 13 5
  let v = mkFF 13 8

  check "F_13: 5 + 8 = 0"
    (addFF u v == zeroFF 13)

  check "F_13: -5 = 8"
    (negFF u == mkFF 13 8)

  check "F_13: 5 * 8 = 1 (40 ≡ 1 mod 13)"
    (mulFF u v == oneFF 13)

  check "F_13: inv(5) = 8"
    (invFF u == mkFF 13 8)

  putStrLn "\nГотово."
