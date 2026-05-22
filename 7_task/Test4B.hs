module Main where

import Task4B

check :: String -> Bool -> IO ()
check name True  = putStrLn $ "[PASS] " ++ name
check name False = putStrLn $ "[FAIL] " ++ name

main :: IO ()
main = do
  putStrLn "=== Задача 4Б: Polynomial ===\n"

  -- P(x) = 3 + 2x + x^2
  let p1 = Poly [3, 2, 1]
  -- Q(x) = 1 + x
  let p2 = Poly [1, 1]
  -- Нулевой многочлен
  let p0 = zeroPoly
  -- Константа 5
  let p5 = Poly [5]

  check "Сложение: (3+2x+x²) + (1+x) = 4+3x+x²"
    (addPoly p1 p2 == Poly [4, 3, 1])

  check "Умножение: (3+2x+x²) * (1+x) = 3+5x+3x²+x³"
    (mulPoly p1 p2 == Poly [3, 5, 3, 1])

  check "Противоположный: -(3+2x+x²) = -3-2x-x²"
    (negatePoly p1 == Poly [-3, -2, -1])

  check "Дифференцирование: d/dx (3+2x+x²) = 2+2x"
    (differentiate p1 == Poly [2, 2])

  check "Дифференцирование константы: d/dx 5 = 0"
    (differentiate p5 == Poly [])

  check "Дифференцирование нуля: d/dx 0 = 0"
    (differentiate p0 == Poly [])

  check "Нормализация убирает старшие нули"
    (normalize (Poly [3, 2, 1, 0, 0]) == Poly [3, 2, 1])

  check "Сложение с нулём: P + 0 = P"
    (addPoly p1 p0 == p1)

  check "Умножение на ноль: P * 0 = 0"
    (mulPoly p1 p0 == Poly [])

  check "Умножение на единицу: P * 1 = P"
    (mulPoly p1 (Poly [1]) == p1)

  check "Степень (3+2x+x²) = 2"
    (degree p1 == 2)

  check "Степень нуля = -1"
    (degree p0 == -1)

  check "Второе дифференцирование: d²/dx²(3+2x+x²) = 2"
    (differentiate (differentiate p1) == Poly [2])

  -- Проверка коммутативности
  check "Коммутативность сложения: P+Q = Q+P"
    (addPoly p1 p2 == addPoly p2 p1)

  check "Коммутативность умножения: P*Q = Q*P"
    (mulPoly p1 p2 == mulPoly p2 p1)

  -- Проверка дистрибутивности
  check "Дистрибутивность: P*(Q+R) = P*Q + P*R"
    (mulPoly p1 (addPoly p2 p5) == addPoly (mulPoly p1 p2) (mulPoly p1 p5))

  putStrLn "\nГотово."
